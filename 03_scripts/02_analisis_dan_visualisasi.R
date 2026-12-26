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
# 1. Disparitas Jawa vs Luar Jawa
with(tabel_disparitas,
     cat(sprintf("%-12s | %6.0f vs %6.0f | %+5.1f%% | p=%s\n",
                 Komoditas, Med_Jawa, Med_Luar_Jawa, Selisih_Pct, p_value),
         sep = ""))

# 2. Top 3 provinsi termahal (12 baris)
with(top3_mahal,
     cat(sprintf("%-12s | %-20s | Rp %6.0f\n",
                 Komoditas, Provinsi, Mean_Rp),
         sep = ""))

# 3. Korelasi Spearman
m <- matriks_spearman
colnames(m) <- rownames(m) <- abbreviate(colnames(m), 5)
print(m)

# Grafik 2: Perbandingan Volatilitas (Koefisien Variasi %) Jawa vs Luar Jawa
p2 <- ggplot(
  tabel_cv,
  aes(x = reorder(Komoditas, CV_Persen), y = CV_Persen, fill = Kategori_Wilayah)
) +
  geom_col(position = position_dodge(width = 0.72), width = 0.65) +
  geom_text(
  
    aes(label = sprintf("%.1f%%", CV_Persen)),
    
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
    caption  = "Sumber: PIHPSN Bank Indonesia | Cabai Rawit: 33 provinsi (Gorontalo tidak tersedia)"
    
  ) +
  theme_minimal(base_size = 11) +
  theme(
    legend.position = "none",
    strip.text      = element_text(face = "bold")
  )

ggsave("04_output/03_disparitas_jawa_luar_jawa.png", p3, width = 9, height = 5.5, dpi = 300)
# 1. Volatilitas (CV%)
tabel_cv %>%
  select(Kom = Komoditas, Wil = Kategori_Wilayah, Mean = Mean_Rp, SD = SD_Rp, CV = CV_Persen) %>%
  as.data.frame()

# 2. Disparitas Jawa vs Luar Jawa
tabel_disparitas %>%
  select(Kom = Komoditas, Jawa = Med_Jawa, LJ = Med_Luar_Jawa, Pct = Selisih_Pct, p = p_value) %>%
  as.data.frame()

# 3. Top 3 provinsi termahal
top3_mahal %>%
  select(Kom = Komoditas, Provinsi, Mean = Mean_Rp) %>%
  as.data.frame()

# 4. Korelasi Spearman (label disingkat agar muat 1 baris)
m_sp <- matriks_spearman
colnames(m_sp) <- rownames(m_sp) <- abbreviate(colnames(m_sp), 5)
m_sp

# 5. Audit nilai Min/Max & cek file grafik di 04_output
df_prov %>%
  group_by(Komoditas) %>%
  summarise(Min = min(Harga), Max = max(Harga), .groups = "drop") %>%
  as.data.frame()

list.files("04_output")
aes(label = sprintf("%.1f%%", CV_Persen))
