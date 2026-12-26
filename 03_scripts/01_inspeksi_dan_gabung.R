library(tidyverse)
library(readxl)
library(lubridate)

# 1. Daftar semua file Excel di folder 01_data_raw
daftar_file <- list.files(
  path = "01_data_raw",
  pattern = "\\.xlsx$",
  full.names = TRUE
)
daftar_file

# 2. Cek struktur tiap file (ukuran, rentang kolom tanggal, dan 3 baris terbawah)
for (f in daftar_file) {
  cat("\n====", basename(f), "====\n")
  tmp <- read_excel(f, col_types = "text")
  cat("Ukuran:", nrow(tmp), "baris x", ncol(tmp), "kolom\n")
  cat("Kolom awal :", paste(head(names(tmp), 4), collapse = " | "), "\n")
  cat("Kolom akhir:", paste(tail(names(tmp), 3), collapse = " | "), "\n")
  cat("3 baris teratas (kolom B):", paste(head(tmp[[2]], 3), collapse = " | "), "\n")
  cat("3 baris terbawah (kolom B):", paste(tail(tmp[[2]], 3), collapse = " | "), "\n")
}
# --- 1. Ringkasan ukuran keempat file dalam 1 tabel kompak ---
ringkasan_file <- map_dfr(daftar_file, function(f) {
  tmp <- read_excel(f, col_types = "text")
  tibble(
    File      = basename(f),
    Baris     = nrow(tmp),
    Kolom     = ncol(tmp),
    Tgl_Awal  = names(tmp)[3],
    Tgl_Akhir = names(tmp)[ncol(tmp)]
  )
})
ringkasan_file

# --- 2. Fungsi baca, ubah format wide -> long, & bersihkan ---
baca_dan_rapikan <- function(path_file) {
  nama_komoditas <- basename(path_file) %>%
    str_remove("^raw_") %>%
    str_remove("\\.xlsx$") %>%
    str_replace_all("_", " ") %>%
    str_to_title()

  read_excel(path_file, col_types = "text") %>%
    rename(No = 1, Provinsi = 2) %>%
    mutate(Provinsi = str_squish(Provinsi)) %>%
    filter(!is.na(Provinsi), Provinsi != "") %>%
    pivot_longer(
      cols      = -c(No, Provinsi),
      names_to  = "Tanggal_Raw",
      values_to = "Harga_Raw"
    ) %>%
    mutate(
      Komoditas = nama_komoditas,
      Tanggal   = dmy(str_remove_all(Tanggal_Raw, "\\s+")),
      Bulan     = floor_date(Tanggal, unit = "month"),
      Harga_Str = str_squish(Harga_Raw) %>%
        na_if("-") %>%
        na_if("") %>%
        str_remove_all(","),
      Harga     = suppressWarnings(as.numeric(Harga_Str))
    ) %>%
    select(Komoditas, Provinsi, Bulan, Tanggal_Asli = Tanggal, Harga, Harga_Raw)
}

# --- 3. Gabungkan semua file ---
df_all <- map_dfr(daftar_file, baca_dan_rapikan)

# Audit: cek apakah ada teks aneh yang gagal diubah jadi angka
df_all %>%
  filter(!is.na(Harga_Raw), !str_squish(Harga_Raw) %in% c("-", ""), is.na(Harga))

# --- 4. Pisahkan baris nasional vs 34 provinsi + petakan Jawa/Luar Jawa ---
df_nasional <- df_all %>%
  filter(Provinsi == "Semua Provinsi") %>%
  select(-Harga_Raw)

provinsi_jawa <- c(
  "Banten", "DKI Jakarta", "Jawa Barat",
  "Jawa Tengah", "DI Yogyakarta", "Jawa Timur"
)

df_provinsi <- df_all %>%
  filter(Provinsi != "Semua Provinsi") %>%
  mutate(
    Kategori_Wilayah = if_else(Provinsi %in% provinsi_jawa, "Jawa", "Luar Jawa")
  ) %>%
  select(-Harga_Raw)

# --- 5. Validasi data bersih ---
cat("Baris df_provinsi :", nrow(df_provinsi), "\n")
cat("Provinsi unik     :", n_distinct(df_provinsi$Provinsi), "\n")
cat("Bulan unik        :", n_distinct(df_provinsi$Bulan), "\n")
cat("Tanggal gagal (NA):", sum(is.na(df_provinsi$Bulan)), "\n")

# Pastikan keenam provinsi Jawa terpetakan tepat (tanpa salah eja)
df_provinsi %>%
  filter(Kategori_Wilayah == "Jawa") %>%
  distinct(Provinsi, Kategori_Wilayah)

# Audit kewajaran rentang harga & persentase NA per komoditas
df_provinsi %>%
  group_by(Komoditas) %>%
  summarise(
    Total_Baris = n(),
    Jumlah_NA   = sum(is.na(Harga)),
    Persen_NA   = round(mean(is.na(Harga)) * 100, 1),
    Min_Harga   = min(Harga, na.rm = TRUE),
    Median      = median(Harga, na.rm = TRUE),
    Max_Harga   = max(Harga, na.rm = TRUE),
    .groups     = "drop"
  )

# --- 6. Ekspor dataset bersih ke 02_data_clean ---
write_csv(df_provinsi, "02_data_clean/harga_pangan_provinsi_clean.csv")
write_csv(df_nasional, "02_data_clean/harga_pangan_nasional_clean.csv")
# --- Cek provinsi yang hilang, Max_Harga, & sebaran NA ---
# 1. Lihat ringkasan keempat file mentah
as.data.frame(ringkasan_file)

# 2. Cari provinsi mana yang tidak ada di Cabai Rawit
prov_beras <- df_provinsi %>% filter(Komoditas == "Beras") %>% distinct(Provinsi) %>% pull(Provinsi)
prov_cabai <- df_provinsi %>% filter(Komoditas == "Cabai Rawit") %>% distinct(Provinsi) %>% pull(Provinsi)

cat("Ada di Beras tapi tidak di Cabai Rawit:\n")
setdiff(prov_beras, prov_cabai)

cat("Ada di Cabai Rawit tapi tidak di Beras:\n")
setdiff(prov_cabai, prov_beras)

# 3. Tampilkan seluruh kolom audit termasuk Max_Harga (tidak terpotong)
df_provinsi %>%
  group_by(Komoditas) %>%
  summarise(
    Total_Baris   = n(),
    Provinsi_Unik = n_distinct(Provinsi),
    Jumlah_NA     = sum(is.na(Harga)),
    Min_Harga     = min(Harga, na.rm = TRUE),
    Median        = median(Harga, na.rm = TRUE),
    Max_Harga     = max(Harga, na.rm = TRUE),
    .groups       = "drop"
  ) %>%
  as.data.frame()

# 4. Lihat provinsi mana saja yang memiliki nilai NA
df_provinsi %>%
  filter(is.na(Harga)) %>%
  count(Komoditas, Provinsi, sort = TRUE) %>%
  as.data.frame()
# Simpan data bersih ke folder 02_data_clean (jika baris 115-116 belum dijalankan)
write_csv(df_provinsi, "02_data_clean/harga_pangan_provinsi_clean.csv")
write_csv(df_nasional, "02_data_clean/harga_pangan_nasional_clean.csv")

# Tampilkan tabel audit utuh di tab baru (bisa di-scroll kanan/kiri)
View(ringkasan_file)

df_provinsi %>%
  group_by(Komoditas) %>%
  summarise(
    Prov_Unik = n_distinct(Provinsi),
    NA_Count  = sum(is.na(Harga)),
    Min_Rp    = min(Harga, na.rm = TRUE),
    Med_Rp    = median(Harga, na.rm = TRUE),
    Max_Rp    = max(Harga, na.rm = TRUE),
    .groups   = "drop"
  ) %>%
  View("Audit_Harga")

df_provinsi %>%
  filter(is.na(Harga)) %>%
  count(Komoditas, Provinsi, sort = TRUE) %>%
  View("Sebaran_NA")
library(tidyverse)
library(lubridate)
library(scales)

# Siapkan folder penyimpanan grafik siap pakai untuk portofolio
dir.create("04_output", showWarnings = FALSE)

# 1. Baca data bersih
df_prov <- read_csv("02_data_clean/harga_pangan_provinsi_clean.csv", show_col_types = FALSE) %>%
  filter(!is.na(Harga))

df_nas <- read_csv("02_data_clean/harga_pangan_nasional_clean.csv", show_col_types = FALSE) %>%
  filter(!is.na(Harga))

# 2. Analisis Volatilitas: Koefisien Variasi (CV = SD / Mean * 100%)
tabel_cv <- df_prov %>%
  group_by(Komoditas, Kategori_Wilayah) %>%
  summarise(
    n_obs     = n(),
    Mean_Rp   = round(mean(Harga)),
    Median_Rp = round(median(Harga)),
    SD_Rp     = round(sd(Harga)),
    CV_Persen = round((sd(Harga) / mean(Harga)) * 100, 1),
    .groups   = "drop"
  ) %>%
  arrange(desc(CV_Persen))

View(tabel_cv, "Tabel_Volatilitas_CV")

# 3. Uji Disparitas Jawa vs Luar Jawa (Median + Uji Mann-Whitney / Wilcoxon)
tabel_disparitas <- df_prov %>%
  group_by(Komoditas) %>%
  summarise(
    Med_Jawa      = median(Harga[Kategori_Wilayah == "Jawa"]),
    Med_Luar_Jawa = median(Harga[Kategori_Wilayah == "Luar Jawa"]),
    Selisih_Rp    = Med_Luar_Jawa - Med_Jawa,
    Selisih_Pct   = round((Med_Luar_Jawa - Med_Jawa) / Med_Jawa * 100, 1),
    p_value       = signif(wilcox.test(Harga ~ Kategori_Wilayah)$p.value, 3),
    .groups       = "drop"
  )

View(tabel_disparitas, "Tabel_Disparitas_Wilayah")

# 4. Top 3 Provinsi Rata-Rata Termahal per Komoditas
top3_mahal <- df_prov %>%
  group_by(Komoditas, Provinsi, Kategori_Wilayah) %>%
  summarise(Mean_Rp = round(mean(Harga)), .groups = "drop") %>%
  group_by(Komoditas) %>%
  slice_max(Mean_Rp, n = 3) %>%
  ungroup()

View(top3_mahal, "Top3_Termahal")

# 5. Korelasi Spearman antar Komoditas (berdasarkan rata-rata bulanan)
df_wide <- df_prov %>%
  group_by(Bulan, Komoditas) %>%
  summarise(Harga_Bulan = mean(Harga), .groups = "drop") %>%
  pivot_wider(names_from = Komoditas, values_from = Harga_Bulan)

matriks_spearman <- round(
  cor(df_wide %>% select(-Bulan), use = "complete.obs", method = "spearman"),
  2
)
matriks_spearman

# =========================================================
# VISUALISASI PORTOFOLIO (otomatis tersimpan ke 04_output/)
# =========================================================

# Grafik 1: Tren Harga Bulanan Nasional (2025-2026)
rata_nas <- df_nas %>%
  group_by(Komoditas) %>%
  summarise(Rata_Periode = mean(Harga), .groups = "drop")

p1 <- ggplot(df_nas, aes(x = Bulan, y = Harga)) +
  geom_line(color = "#1F6F8B", linewidth = 0.9) +
  geom_point(color = "#1F6F8B", size = 1.6) +
  geom_hline(
    data = rata_nas,
    aes(yintercept = Rata_Periode),
    linetype = "dashed", color = "#D95F02", linewidth = 0.6
  ) +
  facet_wrap(~ Komoditas, scales = "free_y", ncol = 2) +
  scale_x_date(date_breaks = "4 months", date_labels = "%b\n%y") +
  scale_y_continuous(labels = label_number(big.mark = ".", decimal.mark = ",")) +
  labs(
    title    = "Tren Harga Bulanan Komoditas Pangan Strategis (Jan 2025 – Nov 2026)",
    subtitle = "Garis putus-putus oranye menunjukkan rata-rata keseluruhan periode (data agregat nasional PIHPSN BI)",
    x        = NULL,
    y        = "Harga (Rp/kg)",
    caption  = "Sumber: PIHPSN Bank Indonesia | Pasar Tradisional"
  ) +
  theme_minimal(base_size = 11) +
  theme(strip.text = element_text(face = "bold"))

ggsave("04_output/01_tren_bulanan_nasional.png", p1, width = 9, height = 5.5, dpi = 300)

# Grafik 2: Perbandingan Volatilitas (Koefisien Variasi %) Jawa vs Luar Jawa
p2 <- ggplot(
  tabel_cv,
  aes(x = reorder(Komoditas, CV_Persen), y = CV_Persen, fill = Kategori_Wilayah)
) +
  geom_col(position = position_dodge(width = 0.72), width = 0.65) +
  geom_text(
    aes(label = paste0(CV_Persen, "%")),
    position = position_dodge(width = 0.72),
    hjust = -0.15, size = 3.2
  ) +
  coord_flip() +
  scale_fill_manual(values = c("Jawa" = "#2C7FB8", "Luar Jawa" = "#E67E22")) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.22))) +
  labs(
    title    = "Tingkat Volatilitas Harga (Koefisien Variasi) per Wilayah",
    subtitle = "Semakin tinggi CV (%), semakin besar risiko fluktuasi biaya bahan baku (2025–2026)",
    x        = NULL,
    y        = "Koefisien Variasi (%)",
    fill     = "Wilayah",
    caption  = "Catatan: Data Cabai Rawit mencakup 33 provinsi (Gorontalo tidak tersedia pada unduhan BI)"
  ) +
  theme_minimal(base_size = 11) +
  theme(legend.position = "top")

ggsave("04_output/02_volatilitas_cv_wilayah.png", p2, width = 8.5, height = 5, dpi = 300)

# Grafik 3: Disparitas Sebaran Harga Jawa vs Luar Jawa (Boxplot)
p3 <- ggplot(df_prov, aes(x = Kategori_Wilayah, y = Harga, fill = Kategori_Wilayah)) +
  geom_boxplot(alpha = 0.85, outlier.alpha = 0.45) +
  facet_wrap(~ Komoditas, scales = "free_y", ncol = 2) +
  scale_fill_manual(values = c("Jawa" = "#2C7FB8", "Luar Jawa" = "#E67E22")) +
  scale_y_continuous(labels = label_number(big.mark = ".", decimal.mark = ",")) +
  labs(
    title    = "Disparitas Sebaran Harga: Pulau Jawa vs. Luar Jawa",
    subtitle = "Distribusi seluruh observasi bulanan tingkat provinsi (Jan 2025 – Nov 2026)",
    x        = NULL,
    y        = "Harga (Rp/kg)",
    caption  = "Sumber: PIHPSN Bank Indonesia | Pasar Tradisional"
  ) +
  theme_minimal(base_size = 11) +
  theme(
    legend.position = "none",
    strip.text      = element_text(face = "bold")
  )

ggsave("04_output/03_disparitas_jawa_luar_jawa.png", p3, width = 9, height = 5.5, dpi = 300)
