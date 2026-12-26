library(tidyverse)
library(lubridate)
library(scales)

dir.create("04_output", showWarnings = FALSE)

# 1. Kamus terjemahan (aman di semua versi dplyr)
map_kom <- c(
  "Bawang Putih" = "Garlic",
  "Beras"        = "Rice",
  "Cabai Rawit"  = "Bird's Eye Chili",
  "Daging Ayam"  = "Chicken Meat"
)

map_wil <- c(
  "Jawa"      = "Java",
  "Luar Jawa" = "Outside Java"
)

# 2. Baca dataset bersih & terjemahkan label
df_prov_en <- read_csv("02_data_clean/harga_pangan_provinsi_clean.csv", show_col_types = FALSE) %>%
  filter(!is.na(Harga)) %>%
  mutate(
    Commodity = unname(map_kom[Komoditas]),
    Region    = unname(map_wil[Kategori_Wilayah])
  )

df_nas_en <- read_csv("02_data_clean/harga_pangan_nasional_clean.csv", show_col_types = FALSE) %>%
  filter(!is.na(Harga)) %>%
  mutate(Commodity = unname(map_kom[Komoditas]))

# 3. Hitung ulang tabel ringkasan versi Inggris
tabel_cv_en <- df_prov_en %>%
  group_by(Commodity, Region) %>%
  summarise(
    n_obs   = n(),
    Mean_Rp = round(mean(Harga)),
    SD_Rp   = round(sd(Harga)),
    CV_Pct  = round((sd(Harga) / mean(Harga)) * 100, 1),
    .groups = "drop"
  ) %>%
  arrange(desc(CV_Pct))

tabel_disparitas_en <- df_prov_en %>%
  group_by(Commodity) %>%
  summarise(
    Med_Java    = median(Harga[Region == "Java"]),
    Med_Outside = median(Harga[Region == "Outside Java"]),
    Diff_Rp     = Med_Outside - Med_Java,
    Diff_Pct    = round((Med_Outside - Med_Java) / Med_Java * 100, 1),
    p_value     = signif(wilcox.test(Harga ~ Region)$p.value, 3),
    .groups     = "drop"
  )

top3_en <- df_prov_en %>%
  group_by(Commodity, Provinsi, Region) %>%
  summarise(Mean_Rp = round(mean(Harga)), .groups = "drop") %>%
  group_by(Commodity) %>%
  slice_max(Mean_Rp, n = 3) %>%
  ungroup()

df_wide_en <- df_prov_en %>%
  group_by(Bulan, Commodity) %>%
  summarise(Monthly_Avg = mean(Harga), .groups = "drop") %>%
  pivot_wider(names_from = Commodity, values_from = Monthly_Avg)

matriks_spearman_en <- round(
  cor(df_wide_en %>% select(-Bulan), use = "complete.obs", method = "spearman"),
  2
)

# 4. Grafik 1 (EN): Monthly National Price Trends
avg_nat_en <- df_nas_en %>%
  group_by(Commodity) %>%
  summarise(Period_Avg = mean(Harga), .groups = "drop")

p1_en <- ggplot(df_nas_en, aes(x = Bulan, y = Harga)) +
  geom_line(color = "#1F6F8B", linewidth = 0.9) +
  geom_point(color = "#1F6F8B", size = 1.6) +
  geom_hline(
    data = avg_nat_en,
    aes(yintercept = Period_Avg),
    linetype = "dashed", color = "#D95F02", linewidth = 0.6
  ) +
  facet_wrap(~ Commodity, scales = "free_y", ncol = 2) +
  scale_x_date(date_breaks = "4 months", date_labels = "%b\n%y") +
  scale_y_continuous(labels = label_number(big.mark = ",", decimal.mark = ".")) +
  labs(
    title    = "Monthly Price Trends of Strategic Food Commodities (Jan 2025 – Nov 2026)",
    subtitle = "Dashed orange line shows overall period average (PIHPSN BI national aggregate)",
    x        = NULL,
    y        = "Price (IDR/kg)",
    caption  = "Source: PIHPSN Bank Indonesia | Traditional Markets"
  ) +
  theme_minimal(base_size = 11) +
  theme(strip.text = element_text(face = "bold"))

ggsave("04_output/01_monthly_trend_national_en.png", p1_en, width = 9, height = 5.5, dpi = 300)

# 5. Grafik 2 (EN): Price Volatility (CV%) by Region
p2_en <- ggplot(
  tabel_cv_en,
  aes(x = reorder(Commodity, CV_Pct), y = CV_Pct, fill = Region)
) +
  geom_col(position = position_dodge(width = 0.72), width = 0.65) +
  geom_text(
    aes(label = sprintf("%.1f%%", CV_Pct)),
    position = position_dodge(width = 0.72),
    hjust = -0.15, size = 3.2
  ) +
  coord_flip() +
  scale_fill_manual(values = c("Java" = "#2C7FB8", "Outside Java" = "#E67E22")) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.22))) +
  labs(
    title    = "Price Volatility (Coefficient of Variation) by Region",
    subtitle = "Higher CV (%) indicates greater raw material cost fluctuation risk (2025–2026)",
    x        = NULL,
    y        = "Coefficient of Variation (%)",
    fill     = "Region",
    caption  = "Source: PIHPSN Bank Indonesia | Note: Bird's Eye Chili covers 33 provinces (Gorontalo unavailable)"
  ) +
  theme_minimal(base_size = 11) +
  theme(legend.position = "top")

ggsave("04_output/02_price_volatility_cv_en.png", p2_en, width = 8.5, height = 5, dpi = 300)

# 6. Grafik 3 (EN): Regional Price Distribution (Java vs. Outside Java)
p3_en <- ggplot(df_prov_en, aes(x = Region, y = Harga, fill = Region)) +
  geom_boxplot(alpha = 0.85, outlier.alpha = 0.45) +
  facet_wrap(~ Commodity, scales = "free_y", ncol = 2) +
  scale_fill_manual(values = c("Java" = "#2C7FB8", "Outside Java" = "#E67E22")) +
  scale_y_continuous(labels = label_number(big.mark = ",", decimal.mark = ".")) +
  labs(
    title    = "Regional Price Disparity: Java vs. Outside Java",
    subtitle = "Distribution of monthly provincial observations (Jan 2025 – Nov 2026)",
    x        = NULL,
    y        = "Price (IDR/kg)",
    caption  = "Source: PIHPSN Bank Indonesia | Bird's Eye Chili: 33 provinces (Gorontalo unavailable)"
  ) +
  theme_minimal(base_size = 11) +
  theme(
    legend.position = "none",
    strip.text      = element_text(face = "bold")
  )

ggsave("04_output/03_regional_disparity_en.png", p3_en, width = 9, height = 5.5, dpi = 300)

# 7. Simpan seluruh angka ke file teks agar mudah dibuka utuh tanpa terpotong di Console
ringkas_teks <- c(
  "=== REGIONAL DISPARITY (Java vs. Outside Java) ===",
  with(tabel_disparitas_en,
       sprintf("%-16s | Java: %6.0f | Outside: %6.0f | Diff: %+6.0f (%+5.1f%%) | p = %s",
               Commodity, Med_Java, Med_Outside, Diff_Rp, Diff_Pct,
               formatC(p_value, format = "g", digits = 3))),
  "",
  "=== TOP 3 MOST EXPENSIVE PROVINCES (Mean IDR/kg) ===",
  with(top3_en,
       sprintf("%-16s | %-20s | IDR %6.0f",
               Commodity, Provinsi, Mean_Rp)),
  "",
  "=== POOLED VOLATILITY (CV%) ===",
  with(tabel_cv_en,
       sprintf("%-16s | %-12s | n=%3d | Mean: %6.0f | SD: %5.0f | CV: %4.1f%%",
               Commodity, Region, n_obs, Mean_Rp, SD_Rp, CV_Pct)),
  "",
  "=== SPEARMAN CORRELATION ===",
  capture.output(print(matriks_spearman_en))
)

writeLines(ringkas_teks, "04_output/summary_metrics_en.txt")
cat("Selesai! Cek 3 grafik *_en.png dan file summary_metrics_en.txt di folder 04_output/\n")
