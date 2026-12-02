# ==============================================================================
# PROYEK AKHIR SEMESTER 3 - EXPLORATORY DATA ANALYSIS (EDA)
# Mata Kuliah  : R untuk Sains Data (3111030017)
# Judul Dataset: Air Quality Data in India 2015 - 2020 (city_day.csv)
# Sumber Data  : Kaggle / Central Pollution Control Board (CPCB) India
# Tema         : Lingkungan (Analisis Kualitas Udara Perkotaan di India)
# ==============================================================================

# Memuat package sesuai modul praktikum (tidyverse & lubridate)
library(tidyverse)
library(lubridate)

# ==============================================================================
# TAHAP 1 & 2: MEMUAT DAN MEMAHAMI STRUKTUR DATA
# ==============================================================================

# 1. Membaca dataset mentah
data_raw <- read_csv("D:/#kumpulan_dataset/R_SDT/city_day.csv")

# 2. Menampilkan 10 baris pertama dan struktur variabel
head(data_raw, 10)
glimpse(data_raw)

# 3. Ringkasan dimensi awal dataset
tibble(
  keterangan = c("Jumlah Baris (Observasi Harian)", "Jumlah Kolom (Variabel)"),
  nilai      = c(nrow(data_raw), ncol(data_raw))
)

# 4. Ringkasan statistik awal
summary(data_raw)

# 5. Pemeriksaan missing value (NA) dan duplikasi data (modul data_cleaning.R)
ringkasan_na <- tibble(
  variabel  = names(data_raw),
  jumlah_na = colSums(is.na(data_raw)),
  persen_na = round(colSums(is.na(data_raw)) / nrow(data_raw) * 100, 2)
) %>%
  arrange(desc(persen_na))

print(ringkasan_na)

cat("Jumlah baris duplikat:", sum(duplicated(data_raw)), "\n")
cat("Jumlah kota unik:", n_distinct(data_raw$City), "\n")
cat("Rentang tanggal:", min(data_raw$Date), "sampai", max(data_raw$Date), "\n")

# 6. Pemeriksaan pencilan (outlier) awal pada AQI dan PM2.5
cat("Jumlah outlier AQI:", length(boxplot.stats(data_raw$AQI)$out), "\n")
cat("Jumlah outlier PM2.5:", length(boxplot.stats(data_raw$PM2.5)$out), "\n")


# ==============================================================================
# TAHAP 3: DATA CLEANING, PENGGABUNGAN DATA & TRANSFORMASI FITUR
# ==============================================================================

# 1. Menghapus baris duplikat & membuang kolom Xylene (>61% NA)
data_clean <- data_raw %>%
  distinct() %>%
  select(-Xylene)

cat("Jumlah baris sebelum distinct():", nrow(data_raw), "\n")
cat("Jumlah baris setelah distinct():", nrow(data_clean), "\n")

# 2. Membersihkan spasi teks nama kota & parsing format tanggal (lubridate)
data_clean <- data_clean %>%
  mutate(
    City = str_trim(City),
    Date = parse_date_time(Date, orders = c("Ymd", "dmy")),
    Date = as.Date(Date)
  )

# 3. Validasi nilai tidak logis (< 0 diubah menjadi NA sebelum imputasi)
data_clean <- data_clean %>%
  mutate(
    PM2.5   = if_else(PM2.5 < 0, NA_real_, PM2.5),
    PM10    = if_else(PM10 < 0, NA_real_, PM10),
    NO      = if_else(NO < 0, NA_real_, NO),
    NO2     = if_else(NO2 < 0, NA_real_, NO2),
    NOx     = if_else(NOx < 0, NA_real_, NOx),
    NH3     = if_else(NH3 < 0, NA_real_, NH3),
    CO      = if_else(CO < 0, NA_real_, CO),
    SO2     = if_else(SO2 < 0, NA_real_, SO2),
    O3      = if_else(O3 < 0, NA_real_, O3),
    Benzene = if_else(Benzene < 0, NA_real_, Benzene),
    Toluene = if_else(Toluene < 0, NA_real_, Toluene),
    AQI     = if_else(AQI < 0, NA_real_, AQI)
  )

# 4. Menghitung median tiap variabel untuk imputasi NA (tahan terhadap outlier)
med_pm25    <- median(data_clean$PM2.5, na.rm = TRUE)
med_pm10    <- median(data_clean$PM10, na.rm = TRUE)
med_no      <- median(data_clean$NO, na.rm = TRUE)
med_no2     <- median(data_clean$NO2, na.rm = TRUE)
med_nox     <- median(data_clean$NOx, na.rm = TRUE)
med_nh3     <- median(data_clean$NH3, na.rm = TRUE)
med_co      <- median(data_clean$CO, na.rm = TRUE)
med_so2     <- median(data_clean$SO2, na.rm = TRUE)
med_o3      <- median(data_clean$O3, na.rm = TRUE)
med_benzene <- median(data_clean$Benzene, na.rm = TRUE)
med_toluene <- median(data_clean$Toluene, na.rm = TRUE)
med_aqi     <- median(data_clean$AQI, na.rm = TRUE)

# Mengisi NA dengan replace_na() (modul data_cleaning.R)
data_clean <- data_clean %>%
  replace_na(list(
    PM2.5   = med_pm25,
    PM10    = med_pm10,
    NO      = med_no,
    NO2     = med_no2,
    NOx     = med_nox,
    NH3     = med_nh3,
    CO      = med_co,
    SO2     = med_so2,
    O3      = med_o3,
    Benzene = med_benzene,
    Toluene = med_toluene,
    AQI     = med_aqi
  ))

# 5. Rekonstruksi kategori AQI_Bucket sesuai standar CPCB India (modul transformasi_data.R)
urutan_bucket <- c("Good", "Satisfactory", "Moderate", "Poor", "Very Poor", "Severe")

data_clean <- data_clean %>%
  mutate(
    AQI_Bucket = case_when(
      AQI <= 50  ~ "Good",
      AQI <= 100 ~ "Satisfactory",
      AQI <= 200 ~ "Moderate",
      AQI <= 300 ~ "Poor",
      AQI <= 400 ~ "Very Poor",
      TRUE       ~ "Severe"
    ),
    AQI_Bucket = factor(AQI_Bucket, levels = urutan_bucket)
  )

# Verifikasi bahwa sudah 0 NA di seluruh kolom
colSums(is.na(data_clean))

# 6. Penggabungan Data dengan Tabel Referensi Wilayah Kota India (modul penggabungan_data.R)
info_kota <- tibble(
  City = c(
    "Ahmedabad", "Aizawl", "Amaravati", "Amritsar", "Bengaluru",
    "Bhopal", "Brajrajnagar", "Chandigarh", "Chennai", "Coimbatore",
    "Delhi", "Ernakulam", "Gurugram", "Guwahati", "Hyderabad",
    "Jaipur", "Jorapokhar", "Kochi", "Kolkata", "Lucknow",
    "Mumbai", "Patna", "Shillong", "Talcher", "Thiruvananthapuram",
    "Visakhapatnam"
  ),
  negara_bagian = c(
    "Gujarat", "Mizoram", "Andhra Pradesh", "Punjab", "Karnataka",
    "Madhya Pradesh", "Odisha", "Chandigarh", "Tamil Nadu", "Tamil Nadu",
    "Delhi", "Kerala", "Haryana", "Assam", "Telangana",
    "Rajasthan", "Jharkhand", "Kerala", "West Bengal", "Uttar Pradesh",
    "Maharashtra", "Bihar", "Meghalaya", "Odisha", "Kerala",
    "Andhra Pradesh"
  ),
  zona_wilayah = c(
    "Barat", "Timur Laut", "Selatan", "Utara", "Selatan",
    "Tengah", "Timur", "Utara", "Selatan", "Selatan",
    "Utara", "Selatan", "Utara", "Timur Laut", "Selatan",
    "Barat", "Timur", "Selatan", "Timur", "Utara",
    "Barat", "Timur", "Timur Laut", "Timur", "Selatan",
    "Selatan"
  )
)

# Cek kecocokan kunci sebelum left_join()
setdiff(data_clean$City, info_kota$City)

data_eda <- data_clean %>%
  left_join(info_kota, by = "City") %>%
  mutate(
    tahun   = year(Date),
    bulan   = month(Date),
    periode = if_else(tahun <= 2019, "Pra-Pandemi (2015-2019)", "Era Pandemi (2020)"),
    periode = factor(periode, levels = c("Pra-Pandemi (2015-2019)", "Era Pandemi (2020)")),
    zona_wilayah = factor(zona_wilayah)
  )

glimpse(data_eda)


# ==============================================================================
# TAHAP 4: ANALISIS STATISTIK DESKRIPTIF & AGREGASI DATA
# ==============================================================================

# 1. Statistik deskriptif lengkap AQI keseluruhan (modul agregasi_data.R)
statistik_aqi <- data_eda %>%
  summarise(
    n              = n(),
    rata_rata      = round(mean(AQI), 2),
    median         = round(median(AQI), 2),
    simpangan_baku = round(sd(AQI), 2),
    minimum        = min(AQI),
    q1             = quantile(AQI, 0.25),
    q3             = quantile(AQI, 0.75),
    maksimum       = max(AQI),
    iqr            = IQR(AQI),
    koef_variasi   = round(sd(AQI) / mean(AQI) * 100, 2)
  )

statistik_aqi %>%
  pivot_longer(everything(), names_to = "statistik", values_to = "nilai")

# 2. Distribusi jumlah dan persentase kategori AQI_Bucket
ringkasan_bucket <- data_eda %>%
  count(AQI_Bucket, name = "jumlah_hari") %>%
  mutate(persentase = round(jumlah_hari / sum(jumlah_hari) * 100, 1))

print(ringkasan_bucket)

# 3. Ringkasan kualitas udara per zona wilayah
ringkasan_zona <- data_eda %>%
  group_by(zona_wilayah) %>%
  summarise(
    jumlah_kota = n_distinct(City),
    jumlah_hari = n(),
    rata_aqi    = round(mean(AQI), 2),
    median_aqi  = round(median(AQI), 2),
    sd_aqi      = round(sd(AQI), 2),
    rata_pm25   = round(mean(PM2.5), 2),
    rata_pm10   = round(mean(PM10), 2),
    .groups     = "drop"
  ) %>%
  arrange(desc(rata_aqi))

print(ringkasan_zona)

# 4. Peringkat 10 kota paling tercemar dan 5 kota terbersih
ringkasan_kota <- data_eda %>%
  group_by(City, negara_bagian, zona_wilayah) %>%
  summarise(
    jumlah_hari = n(),
    rata_aqi    = round(mean(AQI), 2),
    median_aqi  = round(median(AQI), 2),
    maks_aqi    = max(AQI),
    rata_pm25   = round(mean(PM2.5), 2),
    .groups     = "drop"
  ) %>%
  arrange(desc(rata_aqi))

top_10_kota <- ringkasan_kota %>% slice_max(rata_aqi, n = 10)
bot_5_kota  <- ringkasan_kota %>% slice_min(rata_aqi, n = 5)

print(top_10_kota)
print(bot_5_kota)

# 5. Tren tahunan dan perbandingan Pra-Pandemi vs Era Pandemi
tren_tahunan <- data_eda %>%
  group_by(tahun) %>%
  summarise(
    jumlah_hari = n(),
    rata_aqi    = round(mean(AQI), 2),
    median_aqi  = round(median(AQI), 2),
    rata_pm25   = round(mean(PM2.5), 2),
    rata_co     = round(mean(CO), 2),
    .groups     = "drop"
  )

print(tren_tahunan)

perbandingan_periode <- data_eda %>%
  group_by(periode) %>%
  summarise(
    jumlah_hari = n(),
    across(
      c(AQI, PM2.5, PM10, NO2, CO),
      list(rata = ~ round(mean(.x), 2), median = ~ round(median(.x), 2)),
      .names = "{.col}_{.fn}"
    ),
    .groups = "drop"
  )

print(perbandingan_periode)

# Tabel silang periode x kategori AQI_Bucket (format lebar)
data_eda %>%
  count(periode, AQI_Bucket) %>%
  pivot_wider(names_from = AQI_Bucket, values_from = n, values_fill = 0)

# 6. Analisis korelasi dan regresi linear sederhana (modul visualisasi_data.R)
cat("Korelasi PM2.5 vs AQI:", round(cor(data_eda$PM2.5, data_eda$AQI), 4), "\n")
cat("Korelasi CO vs AQI:", round(cor(data_eda$CO, data_eda$AQI), 4), "\n")
cat("Korelasi NO2 vs AQI:", round(cor(data_eda$NO2, data_eda$AQI), 4), "\n")

model_aqi <- lm(AQI ~ PM2.5, data = data_eda)
coef(model_aqi)
summary(model_aqi)


# ==============================================================================
# TAHAP 5: VISUALISASI EKSPLORATIF (MODUL visualisasi_data.R)
# ==============================================================================

# Grafik 1: Horizontal Bar Chart Top 10 Kota dengan Rata-Rata AQI Tertinggi
grafik_1 <- ggplot(top_10_kota, aes(x = reorder(City, rata_aqi), y = rata_aqi)) +
  geom_col(fill = "#0E7C86", width = 0.65) +
  geom_text(aes(label = rata_aqi), hjust = -0.15, size = 3.5) +
  coord_flip() +
  ylim(0, 385) +
  labs(
    title    = "10 Kota di India dengan Rata-Rata Indeks Kualitas Udara (AQI) Tertinggi",
    subtitle = "Periode Pengamatan 2015 - 2020 (Semakin Tinggi AQI, Kualitas Udara Semakin Buruk)",
    x        = "Nama Kota",
    y        = "Rata-Rata AQI",
    caption  = "Sumber: city_day.csv (CPCB India)"
  ) +
  theme_minimal(base_size = 11) +
  theme(plot.title = element_text(face = "bold"))

print(grafik_1)

# Grafik 2: Stacked Fill Bar Chart Proporsi Kategori AQI per Zona Wilayah
grafik_2 <- ggplot(data_eda, aes(x = zona_wilayah, fill = AQI_Bucket)) +
  geom_bar(position = "fill", width = 0.65) +
  scale_fill_brewer(palette = "RdYlGn", direction = -1) +
  labs(
    title    = "Proporsi Kategori Kualitas Udara (AQI Bucket) per Zona Wilayah India",
    subtitle = "Zona Utara dan Barat Memiliki Proporsi Udara Buruk hingga Berbahaya Paling Tinggi",
    x        = "Zona Wilayah Geografis",
    y        = "Proporsi Hari Pengamatan",
    fill     = "Kategori AQI",
    caption  = "Sumber: city_day.csv (n = 29.531)"
  ) +
  theme_minimal(base_size = 11) +
  theme(
    plot.title      = element_text(face = "bold"),
    legend.position = "top"
  )

print(grafik_2)

# Grafik 3: Line Chart Tren Tahunan Rata-Rata AQI & Dampak Pandemi 2020
grafik_3 <- ggplot(tren_tahunan, aes(x = tahun, y = rata_aqi)) +
  geom_line(color = "#1B4F72", linewidth = 1.1) +
  geom_point(color = "#1B4F72", size = 3) +
  geom_text(aes(label = rata_aqi), vjust = -0.9, size = 3.5) +
  geom_vline(xintercept = 2019.5, linetype = "dashed", color = "#C0392B", linewidth = 0.8) +
  annotate(
    "text",
    x = 2018.1,
    y = 130,
    label = "Penurunan Drastis Era Pandemi (2020)",
    hjust = 0,
    size = 3.2,
    color = "#C0392B"
  ) +
  scale_x_continuous(breaks = 2015:2020) +
  scale_y_continuous(limits = c(95, 200)) +
  labs(
    title    = "Tren Rata-Rata Indeks Kualitas Udara (AQI) Tahunan di India (2015 - 2020)",
    subtitle = "Terjadi Penurunan Signifikan Sebesar 32% dari Periode Pra-Pandemi ke Tahun 2020",
    x        = "Tahun Pengamatan",
    y        = "Rata-Rata AQI",
    caption  = "Sumber: city_day.csv"
  ) +
  theme_minimal(base_size = 11) +
  theme(plot.title = element_text(face = "bold"))

print(grafik_3)

# Grafik 4: Histogram dan Kurva Densitas Sebaran Skor AQI (Filter <= 600 agar Jelas)
data_aqi_fokus <- data_eda %>% filter(AQI <= 600)

grafik_4 <- ggplot(data_aqi_fokus, aes(x = AQI)) +
  geom_histogram(
    aes(y = after_stat(density)),
    binwidth = 20,
    fill = "#48C9B0",
    color = "white",
    alpha = 0.75
  ) +
  geom_density(color = "#1A5276", linewidth = 1.1) +
  geom_vline(
    aes(xintercept = median(data_eda$AQI)),
    color = "#C0392B",
    linetype = "dashed",
    linewidth = 0.9
  ) +
  annotate(
    "text",
    x = median(data_eda$AQI) + 15,
    y = 0.0085,
    label = paste0("Median AQI = ", median(data_eda$AQI)),
    hjust = 0,
    size = 3.5,
    color = "#C0392B"
  ) +
  labs(
    title    = "Distribusi Skor AQI Harian (Histogram & Kurva Densitas)",
    subtitle = "Sebaran Condong ke Kanan (Right-Skewed) dengan Puncak Utama di Kategori Moderate",
    x        = "Indeks Kualitas Udara (AQI)",
    y        = "Densitas",
    caption  = "Sumber: city_day.csv (rentang tampilan AQI <= 600)"
  ) +
  theme_minimal(base_size = 11) +
  theme(plot.title = element_text(face = "bold"))

print(grafik_4)

# Grafik 5: Boxplot Sebaran AQI pada 5 Kota Utama + Titik Rata-Rata
kota_utama <- c("Ahmedabad", "Delhi", "Patna", "Lucknow", "Bengaluru")
data_5_kota <- data_eda %>% filter(City %in% kota_utama, AQI <= 700)

grafik_5 <- ggplot(data_5_kota, aes(x = reorder(City, AQI, FUN = median), y = AQI, fill = City)) +
  geom_boxplot(alpha = 0.65, outlier.alpha = 0.2, width = 0.5, show.legend = FALSE) +
  stat_summary(
    fun    = mean,
    geom   = "point",
    shape  = 23,
    size   = 3.5,
    fill   = "white",
    color  = "#C0392B",
    stroke = 1.1
  ) +
  scale_fill_brewer(palette = "Set2") +
  labs(
    title    = "Perbandingan Sebaran AQI pada 5 Kota Utama India",
    subtitle = "Dilengkapi Titik Rata-Rata (Belah Ketupat Putih); Delhi Memiliki Median Tertinggi (257)",
    x        = "Kota",
    y        = "Indeks Kualitas Udara (AQI)",
    caption  = "Sumber: city_day.csv"
  ) +
  theme_minimal(base_size = 11) +
  theme(plot.title = element_text(face = "bold"))

print(grafik_5)

# Grafik 6: Scatter Plot & Regresi Linear Hubungan PM2.5 terhadap AQI
grafik_6 <- ggplot(data_eda, aes(x = PM2.5, y = AQI)) +
  geom_point(aes(color = periode), alpha = 0.25, size = 1.5) +
  geom_smooth(method = "lm", se = TRUE, color = "#C0392B", linewidth = 1) +
  scale_color_manual(values = c("Pra-Pandemi (2015-2019)" = "#2E86C1", "Era Pandemi (2020)" = "#2E7D32")) +
  labs(
    title    = "Hubungan Konsentrasi Partikulat Halus (PM2.5) terhadap Skor AQI",
    subtitle = "Korelasi Positif Kuat (r = 0,63) dengan Garis Regresi Linear",
    x        = "Konsentrasi PM2.5 (ug/m3)",
    y        = "Indeks Kualitas Udara (AQI)",
    color    = "Periode",
    caption  = "Sumber: city_day.csv (n = 29.531)"
  ) +
  theme_minimal(base_size = 11) +
  theme(
    plot.title      = element_text(face = "bold"),
    legend.position = "top"
  )

print(grafik_6)


# ==============================================================================
# EKSPOR HASIL DATA BERSIH, RINGKASAN STATISTIK, DAN GRAFIK
# ==============================================================================

write_csv(data_eda, "city_day_clean.csv")
write_csv(ringkasan_kota, "ringkasan_kualitas_udara_kota.csv")
write_csv(ringkasan_zona, "ringkasan_kualitas_udara_zona.csv")

ggsave("grafik_1_top10_kota_aqi.png", plot = grafik_1, width = 8.5, height = 5, dpi = 300)
ggsave("grafik_2_proporsi_zona_aqi.png", plot = grafik_2, width = 8.5, height = 5, dpi = 300)
ggsave("grafik_3_tren_tahunan_aqi.png", plot = grafik_3, width = 8.5, height = 5, dpi = 300)
ggsave("grafik_4_distribusi_aqi.png", plot = grafik_4, width = 8, height = 5, dpi = 300)
ggsave("grafik_5_boxplot_5_kota.png", plot = grafik_5, width = 8, height = 5, dpi = 300)
ggsave("grafik_6_regresi_pm25_aqi.png", plot = grafik_6, width = 8.5, height = 5.5, dpi = 300)

cat("Seluruh tahapan EDA Kualitas Udara India selesai! File CSV dan 6 grafik PNG telah disimpan.\n")