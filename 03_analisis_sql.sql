-- =====================================================================
-- Analisis & Audit Harga Pangan Strategis Indonesia (SQLite)
-- Dataset : PIHPSN Bank Indonesia (Jan 2025 - Nov 2026)
-- Sumber  : harga_pangan_provinsi_clean.csv (tabel: harga_pangan_provinsi_clean)
-- Catatan : Dijalankan di SQLite (sqliteonline.com)
-- =====================================================================

-- 1. Persiapan tabel bersih ('NA' / kosong -> NULL, Harga -> REAL)
DROP TABLE IF EXISTS data_clean;

CREATE TABLE data_clean AS
SELECT
  Komoditas,
  Provinsi,
  Bulan,
  Tanggal_Asli,
  CASE
    WHEN TRIM(Harga) IN ('NA', '') OR Harga IS NULL THEN NULL
    ELSE CAST(Harga AS REAL)
  END AS Harga,
  Kategori_Wilayah
FROM harga_pangan_provinsi_clean;

-- 2. Tabel referensi ambang anggaran simulasi (PRIMARY KEY cegah fan-out JOIN)
DROP TABLE IF EXISTS ref_risiko;

CREATE TABLE ref_risiko (
  Komoditas TEXT PRIMARY KEY,
  Batas_Anggaran REAL,
  Kategori_Risiko TEXT
);

INSERT INTO ref_risiko VALUES
  ('Cabai Rawit', 50000, 'Tinggi'),
  ('Bawang Putih', 42000, 'Sedang'),
  ('Daging Ayam', 40000, 'Sedang'),
  ('Beras', 16000, 'Rendah');

-- 3. Audit kelengkapan data per komoditas
-- Target: 3.105 total | 3.058 valid | 47 NULL
-- (Bawang Putih, Beras, Daging Ayam: 782 | 776 | 6; Cabai Rawit: 759 | 730 | 29)
SELECT
  Komoditas,
  COUNT(*) AS total_baris,
  COUNT(Harga) AS harga_valid,
  COUNT(*) - COUNT(Harga) AS harga_null
FROM data_clean
GROUP BY Komoditas;

-- 4. Replikasi pivot harga per komoditas & wilayah
-- Catatan: SQLite standar tidak memiliki fungsi STDEV() bawaan
SELECT
  Komoditas,
  Kategori_Wilayah,
  COUNT(Harga) AS harga_valid,
  ROUND(AVG(Harga), 2) AS rata_rata,
  MIN(Harga) AS harga_min,
  MAX(Harga) AS harga_max
FROM data_clean
GROUP BY Komoditas, Kategori_Wilayah
ORDER BY rata_rata DESC;

-- 5. Radar provinsi dengan bulan valid < 23 (hanya dari baris yang tersedia)
SELECT
  Provinsi,
  Komoditas,
  COUNT(Harga) AS bulan_valid,
  COUNT(*) - COUNT(Harga) AS bulan_null
FROM data_clean
GROUP BY Provinsi, Komoditas
HAVING COUNT(Harga) < 23
ORDER BY bulan_valid ASC, Provinsi, Komoditas;

-- 6. Audit penuh kombinasi Provinsi x Komoditas (menangkap Gorontalo - Cabai Rawit = 0)
WITH semua_kombinasi AS (
  SELECT p.Provinsi, k.Komoditas
  FROM (SELECT DISTINCT Provinsi FROM data_clean) p
  CROSS JOIN (SELECT DISTINCT Komoditas FROM data_clean) k
)
SELECT
  s.Provinsi,
  s.Komoditas,
  COUNT(d.Harga) AS bulan_valid
FROM semua_kombinasi s
LEFT JOIN data_clean d
  ON s.Provinsi = d.Provinsi
  AND s.Komoditas = d.Komoditas
GROUP BY s.Provinsi, s.Komoditas
HAVING COUNT(d.Harga) < 23
ORDER BY bulan_valid ASC, s.Provinsi, s.Komoditas;

-- 7. Klasifikasi status risiko anggaran (pengganti XLOOKUP + IFS)
-- Target: Aman 1.743 | Waspada 939 | Bahaya 376 | Data Kosong 47
WITH status_tabel AS (
  SELECT
    d.Komoditas,
    d.Provinsi,
    d.Harga,
    r.Batas_Anggaran,
    r.Kategori_Risiko,
    CASE
      WHEN d.Harga IS NULL THEN 'Data Kosong'
      WHEN d.Harga > r.Batas_Anggaran * 1.2 THEN 'Bahaya'
      WHEN d.Harga > r.Batas_Anggaran THEN 'Waspada'
      ELSE 'Aman'
    END AS status_harga
  FROM data_clean d
  LEFT JOIN ref_risiko r
    ON d.Komoditas = r.Komoditas
)
SELECT
  status_harga,
  COUNT(*) AS jumlah_baris
FROM status_tabel
GROUP BY status_harga
ORDER BY jumlah_baris DESC;

-- 8. Provinsi dengan rata-rata Cabai Rawit di atas rata-rata keseluruhan (Subquery)
-- Temuan teratas: Kalimantan Utara (96028.26) & Maluku Utara (95113.64)
SELECT
  Provinsi,
  COUNT(Harga) AS bulan_valid,
  ROUND(AVG(Harga), 2) AS rata_rata_provinsi
FROM data_clean
WHERE Komoditas = 'Cabai Rawit'
GROUP BY Provinsi
HAVING AVG(Harga) > (
  SELECT AVG(Harga)
  FROM data_clean
  WHERE Komoditas = 'Cabai Rawit'
)
ORDER BY rata_rata_provinsi DESC;
