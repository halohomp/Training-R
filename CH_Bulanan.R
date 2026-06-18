# ==============================================================================
# SCRIPT VISUALISASI CURAH HUJAN BULANAN OTOMATIS (APRIL - JUNI)
# Sumber Data: Agregasi Otomatis dari File Rekap Harian AWS/ARG
# ==============================================================================

# 1. LOAD LIBRARY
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

# 2. PENGATURAN & PATH
periode_analisis <- "April - Juni 2026"
tgl_update       <- format(Sys.Date(), "%d %B %Y")
path_shp         <- "D:/Cuhar/SHP_Master/"
path_master      <- "D:/Cuhar/Daftar Stasiun.xlsx"

# Pengaturan Rentang Tanggal Bulanan
apr_start <- as.Date("2026-04-01"); apr_end <- as.Date("2026-04-30")
mei_start <- as.Date("2026-05-01"); mei_end <- as.Date("2026-05-31")
jun_start <- as.Date("2026-06-01"); jun_end <- as.Date("2026-06-30")

# 3. LOAD DATA SPASIAL & MASTER STASIUN
message("Membaca data spasial dan Master Stasiun...")
peta_sumut <- read_sf(paste0(path_shp, "kabupaten_sumut.shp")) %>% st_set_crs(4326)
danau_toba <- read_sf(paste0(path_shp, "danau_toba.shp")) %>% st_set_crs(4326)

master_stasiun <- suppressMessages(read_excel(path_master))
# Standarisasi nama kolom dan koordinat
if("nama" %in% names(master_stasiun) && !("Stasiun" %in% names(master_stasiun))) {
  master_stasiun <- master_stasiun %>% rename(Stasiun = nama)
}
master_stasiun <- master_stasiun %>%
  mutate(
    latitude  = as.numeric(str_replace_all(as.character(latitude), ",", ".")),
    longitude = as.numeric(str_replace_all(as.character(longitude), ",", "."))
  )

# 4. FUNGSI AKUMULASI DATA BULANAN OTOMATIS
get_bulanan_data <- function(start_date, end_date) {
  rentang <- seq(start_date, end_date, by="day")
  
  # Looping membaca seluruh file rekap dalam satu bulan
  list_data <- lapply(rentang, function(t) {
    folder_t <- format(t, "%d%b%y")
    path <- paste0("D:/Cuhar/", folder_t, "/REKAP_Curah_Hujan_", t, ".xlsx")
    
    # Hanya baca jika file sudah didownload/tersedia
    if(file.exists(path)) {
      df <- suppressMessages(read_excel(path))
      if("RR_Maks_Harian" %in% names(df)) {
        df$RR_Maks_Harian <- suppressWarnings(as.numeric(str_replace_all(as.character(df$RR_Maks_Harian), ",", ".")))
        return(df %>% select(id, RR_Maks_Harian))
      }
    }
    return(NULL)
  })
  
  gabungan_harian <- bind_rows(list_data)
  
  if(nrow(gabungan_harian) == 0) {
    gabungan_harian <- data.frame(id = character(), RR_Maks_Harian = numeric())
  }
  
  # Hitung total bulanan per stasiun
  rekap_bulanan <- gabungan_harian %>%
    group_by(id) %>%
    summarise(total = sum(RR_Maks_Harian, na.rm = TRUE), .groups = 'drop')
  
  # Gabungkan dengan Master Koordinat
  master_stasiun %>%
    left_join(rekap_bulanan, by = "id") %>%
    mutate(total = replace_na(total, 0)) %>%
    filter(!is.na(latitude), !is.na(longitude))
}

# 5. PENGATURAN KATEGORI & WARNA BULANAN
warna_palet <- c(
  "1. No Rain"="#FFFFFF", 
  "2. Rendah (0-100 mm)"="#C1F3FF", 
  "3. Menengah I (101-200 mm)"="#4E84FF", 
  "4. Menengah II (201-300 mm)"="#2219FF", 
  "5. Tinggi (301-500 mm)"="#FFA500", 
  "6. Sangat Tinggi (>500 mm)"="#FF0000"
)

# 6. EKSEKUSI DATA PER BULAN & KLASIFIKASI
message("Menghitung akumulasi curah hujan per Bulan...")
apr <- get_bulanan_data(apr_start, apr_end) %>% mutate(Index = "April 2026")
mei <- get_bulanan_data(mei_start, mei_end) %>% mutate(Index = "Mei 2026")
jun <- get_bulanan_data(jun_start, jun_end) %>% mutate(Index = "Juni 2026\n(s/d Data Tersedia)")

data_combined <- bind_rows(apr, mei, jun) %>%
  mutate(
    kriteria = cut(total, 
                   breaks = c(-Inf, 0, 100, 200, 300, 500, Inf),
                   labels = names(warna_palet),
                   include.lowest = TRUE),
    kriteria = factor(kriteria, levels = names(warna_palet)), # Kunci label agar legenda tidak error
    Index = factor(Index, levels = unique(Index))
  )

stasiun_sf <- st_as_sf(data_combined, coords = c("longitude", "latitude"), crs = 4326, remove = FALSE)

# 7. VISUALISASI FINAL (PANEL FACET 3 BULAN)
message("Membangun visualisasi peta spasial bulanan...")
peta_final <- ggplot() +
  geom_sf(data = peta_sumut, fill = "#FBFBFB", color = "#D0D0D0", linewidth = 0.3) +
  geom_sf(data = danau_toba, fill = "#A2D2FF", color = "#5FA8D3", linewidth = 0.2) +
  
  # Titik lokasi stasiun (Bulat dengan tepi hitam)
  geom_sf(data = stasiun_sf, aes(fill = kriteria, size = total), 
          shape = 21, color = "black", stroke = 0.4, alpha = 0.8) +
  
  # Munculkan label stasiun jika curah hujan bulanan >= 300 mm
  geom_text_repel(
    data = subset(stasiun_sf, total >= 300), 
    aes(x = longitude, y = latitude, label = paste0(Stasiun, "\n", round(total, 1), " mm")),
    size = 2.3, fontface = "bold", box.padding = 0.4, min.segment.length = 0
  ) +
  
  scale_size_continuous(range = c(2, 7), guide = "none") + 
  
  scale_fill_manual(
    values = warna_palet, 
    name = "Keterangan Kategori Bulanan:",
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
    title = "PETA MONITORING DISTRIBUSI CURAH HUJAN BULANAN",
    subtitle = paste("Analisis Spasial Provinsi Sumatera Utara Periode", toupper(periode_analisis)),
    caption = paste0("Sumber: Data Stasiun BMKG, ARG dan AWS Prop. Sumatera Utara\nUpdated: ", tgl_update)
  ) +
  
  theme_minimal() +
  theme(
    legend.position = "bottom",
    legend.box = "vertical",
    legend.title = element_text(face = "bold", size = 10),
    legend.text = element_text(size = 9),
    strip.text = element_text(face = "bold", size = 11, colour = "black", margin = margin(b=10)),
    plot.title = element_text(face = "bold", size = 14, hjust = 0.5, colour = "black"),
    plot.subtitle = element_text(face = "bold", size = 11, hjust = 0.5, margin = margin(b=15)),
    axis.text = element_text(size = 8, color = "black"),
    panel.border = element_rect(color = "gray50", fill = NA, linewidth = 0.5)
  )

# 8. SIMPAN OUTPUT PETA
nama_output <- "D:/Cuhar/Peta_CH_Bulanan_April_Juni2026.png"
ggsave(nama_output, plot = peta_final, width = 16, height = 9, dpi = 300)

message("=========================================================")
message("BERHASIL! Peta Bulanan telah disimpan di: ", nama_output)
message("=========================================================")