# --- 1. LOAD LIBRARIES ---
library(sf); library(readxl); library(ggplot2); library(ggspatial); library(dplyr)
library(tidyr); library(forcats); library(stringr); library(ggrepel); library(lubridate)

# --- 2. KONFIGURASI ---
tgl_ref       <- as.Date("2026-06-15") # Tanggal referensi
path_shp      <- "D:/Cuhar/SHP_Master/"
master_stasiun <- read_excel("D:/Cuhar/Daftar Stasiun.xlsx") %>% select(id, nama, latitude, longitude)

# --- 3. FUNGSI AKUMULASI DATA (REVISI) ---
get_accumulated_data <- function(tgl_mulai, tgl_akhir) {
  rentang <- seq(as.Date(tgl_mulai), as.Date(tgl_akhir), by="day")
  
  list_data <- lapply(rentang, function(t) {
    path <- paste0("D:/Cuhar/", format(t, "%d%b%y"), "/REKAP_Curah_Hujan_", t, ".xlsx")
    if(file.exists(path)) read_excel(path) else NULL
  })
  
  bind_rows(list_data) %>%
    group_by(id) %>%
    summarise(total = sum(RR_Maks_Harian, na.rm = TRUE), .groups = 'drop') %>%
    left_join(master_stasiun, by = "id") %>%
    # MEMBUANG STASIUN TANPA KOORDINAT
    filter(!is.na(latitude), !is.na(longitude))
}

# --- 4. PEMBUATAN LABEL TANGGAL DINAMIS ---
# Menghasilkan format tanggal DD-MM-YYYY secara otomatis
lbl_1 <- paste0("RR 1 Hari\n(", format(tgl_ref, "%d-%m-%Y"), ")")
lbl_3 <- paste0("RR 3 Hari\n(", format(tgl_ref - 2, "%d-%m-%Y"), " s.d ", format(tgl_ref, "%d-%m-%Y"), ")")
lbl_5 <- paste0("RR 5 Hari\n(", format(tgl_ref - 4, "%d-%m-%Y"), " s.d ", format(tgl_ref, "%d-%m-%Y"), ")")

# --- 5. PEMROSESAN DATA (RR1, RR3, RR5) ---
# Memasukkan label dinamis ke dalam data
rr1 <- get_accumulated_data(tgl_ref, tgl_ref) %>% mutate(Index = lbl_1)
rr3 <- get_accumulated_data(tgl_ref - 2, tgl_ref) %>% mutate(Index = lbl_3)
rr5 <- get_accumulated_data(tgl_ref - 4, tgl_ref) %>% mutate(Index = lbl_5)

data_combined <- bind_rows(rr1, rr3, rr5) %>%
  mutate(
    kriteria = cut(total, breaks = c(-Inf, 0, 1, 5, 10, 25, 50, 100, Inf),
                   labels = c("No Rain", "0-1", "1-5", "5-10", "10-25", "25-50", "50-100", ">100"),
                   include.lowest = TRUE),
    # Mengunci urutan panel peta berdasarkan label yang baru dibuat
    Index = factor(Index, levels = c(lbl_1, lbl_3, lbl_5))
  )

stasiun_sf <- st_as_sf(data_combined, coords = c("longitude", "latitude"), crs = 4326, remove = FALSE)

# --- 6. VISUALISASI (GGPLOT2) ---
peta_sumut <- read_sf(paste0(path_shp, "kabupaten_sumut.shp")) %>% st_set_crs(4326)
danau_toba <- read_sf(paste0(path_shp, "danau_toba.shp")) %>% st_set_crs(4326)

peta_final <- ggplot() +
  geom_sf(data = peta_sumut, fill = "#FBFBFB", color = "#D0D0D0", linewidth = 0.3) +
  geom_sf(data = danau_toba, fill = "#A2D2FF", color = "#5FA8D3", linewidth = 0.2) +
  geom_sf(data = stasiun_sf, aes(fill = kriteria, size = total), shape = 21, color = "black", stroke = 0.4) +
  facet_wrap(~Index, ncol = 3) +
  scale_fill_manual(values = c("No Rain" = "white", "0-1" = "#C1F3FF", "1-5" = "#85D4FF", 
                               "5-10" = "#4E84FF", "10-25" = "#2219FF", "25-50" = "green", 
                               "50-100" = "yellow", ">100" = "red", "No Data" = "#E0E0E0")) +
  theme_minimal() +
  theme(
    strip.text = element_text(face = "bold", size = 11, margin = margin(b = 10)),
    plot.title = element_text(hjust = 0.5, face = "bold", size = 14, margin = margin(b = 5)), # Judul di tengah
    plot.subtitle = element_text(hjust = 0.5, size = 11, margin = margin(b = 15))             # Sub-judul di tengah
  ) +
  labs(title = "RAINFALL MONITORING - NORTH SUMATRA", subtitle = paste("Analisis Spasial Akumulasi Curah Hujan Otomatis per", format(tgl_ref, "%d %B %Y")))

# --- 7. SAVE ---
# Membuat path dinamis menuju folder Plot di dalam folder tanggal
nama_folder <- format(tgl_ref, "%d%b%y")
folder_plot <- paste0("D:/Cuhar/", nama_folder, "/Plot/")

# Pastikan foldernya sudah ada, jika belum otomatis dibuat
if (!dir.exists(folder_plot)) dir.create(folder_plot, recursive = TRUE)

# Menentukan nama file akhir (ditambah tanggal agar tidak tertimpa besoknya)
nama_file_png <- paste0(folder_plot, "Monitoring_Hujan_", tgl_ref, ".png")

# Eksekusi simpan
ggsave(nama_file_png, plot = peta_final, width = 13, height = 8.5, dpi = 300)

cat("\nPeta spasial berhasil disimpan di:\n", nama_file_png, "\n")