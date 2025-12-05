library(ggplot2)
library(sf)
library(dplyr)
library(geodata) # Menggunakan paket baru

file_path <- "C:/Users/SANDI/Downloads/New folder/Presentase Penyelesaian Tindak Pidana di Indonesia tahun 2021-2022.csv"
data_kriminalitas <- read.csv(file_path)

# Membersihkan nama kolom
colnames(data_kriminalitas) <- c("provinsi", "jumlah_2021", "jumlah_2022", "penyelesaian_2021", "penyelesaian_2022")

# Data akan diunduh dan disimpan di direktori kerja Anda (path=".")
peta_indonesia <- gadm(country = "IDN", level = 1, path = ".")

# Mengonversi data peta ke format 'sf' yang kompatibel dengan ggplot2
peta_sf <- st_as_sf(peta_indonesia)

data_kriminalitas$provinsi <- toupper(data_kriminalitas$provinsi)
peta_sf$NAME_1 <- toupper(peta_sf$NAME_1)

# Penyesuaian manual (tambahkan jika ada nama provinsi lain yang tidak cocok)
data_kriminalitas$provinsi[data_kriminalitas$provinsi == "METRO JAYA"] <- "DKI JAKARTA"
data_kriminalitas$provinsi[data_kriminalitas$provinsi == "KEP. BANGKA BELITUNG"] <- "BANGKA-BELITUNG"
data_kriminalitas$provinsi[data_kriminalitas$provinsi == "KEP. RIAU"] <- "KEPULAUAN RIAU"
data_kriminalitas$provinsi[data_kriminalitas$provinsi == "D I YOGYAKARTA"] <- "YOGYAKARTA"

peta_kriminalitas <- peta_sf %>%
  left_join(data_kriminalitas, by = c("NAME_1" = "provinsi"))

ggplot(data = peta_kriminalitas) +
  geom_sf(aes(fill = jumlah_2022), color = "white", size = 0.2) +
  scale_fill_viridis_c(option = "plasma", name = "Jumlah Tindak Pidana (2022)", na.value = "grey80") +
  labs(
    title = "Peta Persebaran Tindak Pidana di Indonesia",
    subtitle = "Berdasarkan Jumlah Kasus pada Tahun 2022",
    caption = "Sumber: Data yang Anda sediakan"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(hjust = 0.5, face = "bold", size = 16),
    plot.subtitle = element_text(hjust = 0.5, size = 12),
    legend.position = "bottom",
    legend.key.width = unit(2, "cm")
  )

# Menyimpan peta sebagai file gambar
ggsave("peta_kriminalitas_2022.png", width = 12, height = 7, dpi = 300)