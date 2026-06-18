# ==============================================================================
# SCRIPT VISUALISASI DASARIAN OTOMATIS (DARI REKAP HARIAN KE PETA)
# ==============================================================================

# Load Library
suppressPackageStartupMessages({
  library(sf)
  library(readxl)
  library(ggplot2)
  library(ggspatial)
  library(dplyr)
  library(tidyr)
  library(forcats)
  library(stringr)
  library(ggrepel)
  library(lubridate)
})

# 1. PENGATURAN TANGGAL & PATH
bulan_tahun  <- "Juni 2026"
tgl_update   <- "17 Juni 2026" # Silakan disesuaikan dengan tanggal update Anda
path_shp     <- "D:/Cuhar/SHP_Master/"
path_master  <- "D:/Cuhar/Daftar Stasiun.xlsx"

# Pengaturan Rentang Tanggal Dasarian untuk JUNI 2026
das1_start <- as.Date("2026-06-01"); das1_end <- as.Date("2026-06-10")
das2_start <- as.Date("2026-06-11"); das2_end <- as.Date("2026-06-20")
das3_start <- as.Date("2026-06-21"); das3_end <- as.Date("2026-06-30") # Juni sampai tanggal 30

# 2. LOAD DATA SPASIAL & MASTER STASIUN
message("Membaca data spasial dan Master Stasiun...")
peta_sumut  <- read_sf(paste0(path_shp, "kabupaten_sumut.shp")) %>% st_set_crs(4326)
danau_toba  <- read_sf(paste0(path_shp, "danau_toba.shp")) %>% st_set_crs(4326)

master_stasiun <- suppressMessages(read_excel(path_master))
# Deteksi otomatis nama kolom stasiun
if("nama" %in% names(master_stasiun) && !("Stasiun" %in% names(master_stasiun))) {
  master_stasiun <- master_stasiun %>% rename(Stasiun = nama)
}
# Bersihkan koordinat (ganti koma jadi titik)
master_stasiun <- master_stasiun %>%
  mutate(
    latitude  = as.numeric(str_replace(as.character(latitude), ",", ".")),
    longitude = as.numeric(str_replace(as.character(longitude), ",", "."))
  )

# 3. FUNGSI AKUMULASI DATA DASARIAN OTOMATIS
get_dasarian_data <- function(start_date, end_date) {
  rentang <- seq(start_date, end_date, by="day")
  
  # Membaca seluruh file rekap dalam rentang tanggal
  list_data <- lapply(rentang, function(t) {
    folder_t <- format(t, "%d%b%y") # Format folder sesuai standar Anda (misal: 16Jun26)
    path <- paste0("D:/Cuhar/", folder_t, "/REKAP_Curah_Hujan_", t, ".xlsx")
    
    if(file.exists(path)) {
      df <- suppressMessages(read_excel(path))
      # Pastikan kolom menjadi numerik
      if("RR_Maks_Harian" %in% names(df)) {
        df$RR_Maks_Harian <- suppressWarnings(as.numeric(str_replace(as.character(df$RR_Maks_Harian), ",", ".")))
        return(df %>% select(id, RR_Maks_Harian))
      }
    }
    return(NULL)
  })
  
  gabungan_harian <- bind_rows(list_data)
  
  # Proteksi jika tidak ada data sama sekali (misal belum ada data yang didownload)
  if(nrow(gabungan_harian) == 0) {
    gabungan_harian <- data.frame(id = character(), RR_Maks_Harian = numeric())
  }
  
  # Hitung akumulasi dan gabungkan dengan master stasiun
  rekap_dasarian <- gabungan_harian %>%
    group_by(id) %>%
    summarise(total = sum(RR_Maks_Harian, na.rm = TRUE), .groups = 'drop')
  
  master_stasiun %>%
    left_join(rekap_dasarian, by = "id") %>%
    mutate(total = replace_na(total, 0)) %>% # Stasiun tanpa data di hari terkait dianggap 0
    filter(!is.na(latitude), !is.na(longitude))
}

# 4. PENGATURAN KATEGORI & WARNA (Dikunci agar legenda tidak error)
warna_palet <- c(
  "1. No Rain"="#FFFFFF", "2. Rendah (0-50 mm)"="#C1F3FF", "3. Menengah (50-100 mm)"="#4E84FF", 
  "4. Tinggi (100-150 mm)"="#2219FF", "5. Waspada (150-200 mm)"="#FFFF00", 
  "6. Siaga (200-300 mm)"="#FFA500", "7. Awas (>300 mm)"="#FF0000"
)

# 5. EKSEKUSI DATA PER DASARIAN & KLASIFIKASI
message("Menghitung akumulasi curah hujan per Dasarian...")
d1 <- get_dasarian_data(das1_start, das1_end) %>% mutate(Index = paste0("Dasarian I\n(1 - 10 ", bulan_tahun, ")"))
d2 <- get_dasarian_data(das2_start, das2_end) %>% mutate(Index = paste0("Dasarian II\n(11 - 20 ", bulan_tahun, ")"))
d3 <- get_dasarian_data(das3_start, das3_end) %>% mutate(Index = paste0("Dasarian III\n(21 - End ", bulan_tahun, ")"))

data_combined <- bind_rows(d1, d2, d3) %>%
  mutate(
    kriteria = cut(total, 
                   breaks = c(-Inf, 0, 50, 100, 150, 200, 300, Inf),
                   labels = names(warna_palet),
                   include.lowest = TRUE),
    kriteria = factor(kriteria, levels = names(warna_palet)), # Kunci label
    Index = factor(Index, levels = unique(Index))
  )

stasiun_sf <- st_as_sf(data_combined, coords = c("longitude", "latitude"), crs = 4326, remove = FALSE)

# 6. VISUALISASI FINAL (LEGENDA BULAT)
message("Membangun visualisasi peta spasial...")
peta_final <- ggplot() +
  geom_sf(data = peta_sumut, fill = "#FBFBFB", color = "#D0D0D0", linewidth = 0.3) +
  geom_sf(data = danau_toba, fill = "#A2D2FF", color = "#5FA8D3", linewidth = 0.2) +
  
  # Titik stasiun utama (Bulat, shape=21)
  geom_sf(data = stasiun_sf, aes(fill = kriteria, size = total), 
          shape = 21, color = "black", stroke = 0.4, alpha = 0.8) +
  
  # Label hanya untuk nilai >= 150 mm
  geom_text_repel(
    data = subset(stasiun_sf, total >= 150), 
    aes(x = longitude, y = latitude, label = paste0(Stasiun, "\n", round(total,0), " mm")),
    size = 2.5, fontface = "bold", box.padding = 0.5, min.segment.length = 0
  ) +
  
  scale_size_continuous(range = c(2, 8), guide = "none") + 
  scale_fill_manual(
    values = warna_palet, 
    name = "Keterangan Kategori:",
    drop = FALSE,
    guide = guide_legend(
      nrow = 2, byrow = TRUE,
      override.aes = list(size = 5, shape = 21, stroke = 0.4) 
    )
  ) +
  
  facet_wrap(~Index, ncol = 3) +
  scale_x_continuous(breaks = seq(97, 100, by = 1), labels = function(x) paste0(x, "°E")) +
  scale_y_continuous(labels = function(x) paste0(x, "°N")) +
  
  labs(
    title = "PETA MONITORING DAN PELUANG CURAH HUJAN TINGGI DASARIAN",
    subtitle = paste("Analisis Spasial Berdasarkan Ambang Batas Peringatan Dini", toupper(bulan_tahun)),
    caption = paste0("Sumber: Data Stasiun BMKG, ARG dan AWS Prop. Sumatera Utara\nUpdated: ", tgl_update)
  ) +
  
  theme_minimal() +
  theme(
    legend.position = "bottom",
    legend.box = "vertical",
    legend.title = element_text(face = "bold", size = 10),
    legend.text = element_text(size = 9),
    strip.text = element_text(face = "bold", size = 11, colour = "black", margin = margin(b=10)),
    plot.title = element_text(face = "bold", size = 15, hjust = 0.5, colour = "black"),
    plot.subtitle = element_text(face = "bold", size = 12, hjust = 0.5, margin = margin(b=15)),
    axis.text = element_text(size = 8, color = "black"),
    panel.border = element_rect(color = "gray50", fill = NA, linewidth = 0.5)
  )

# 7. SIMPAN PETA
nama_output <- paste0("D:/Cuhar/Peta_Dasarian_", str_replace_all(bulan_tahun, " ", ""), ".png")
ggsave(nama_output, plot = peta_final, width = 15, height = 9, dpi = 300)

message("=========================================================")
message("BERHASIL! Peta Dasarian telah disimpan di: ", nama_output)
message("=========================================================")