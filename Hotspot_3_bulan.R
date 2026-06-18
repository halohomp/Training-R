# ==============================================================================
# SCRIPT UTUH: LAPORAN HOTSPOT & PETA MONITORING (April - Juni 2026)
# ==============================================================================

library(tidyverse)
library(sf)
library(openxlsx)
library(data.table)

# 1. PARAMETER & DIREKTORI
# ------------------------------------------------------------------------------
base_path    <- "D:/Hotspot"
target_thn   <- "2026"
# Menyesuaikan daftar bulan menjadi April, Mei, Juni
list_bulan   <- c("04_APRIL", "05_MEI", "06_JUNI") 
path_output  <- file.path(base_path, target_thn, "Output_Final")
shp_master   <- "D:/Hotspot/SHP_Master"

if(!dir.exists(path_output)) dir.create(path_output, recursive = TRUE)

# Fungsi aman untuk load SHP
load_shp_safe <- function(f) {
  s <- st_read(file.path(shp_master, f), quiet = TRUE)
  if (is.na(st_crs(s))) st_set_crs(s, 4326) else st_transform(s, 4326)
}

p_kab <- load_shp_safe("kabupaten_sumut.shp")
p_dan <- load_shp_safe("danau_toba.shp")

# 2. PROSES DATA & EXCEL PER BULAN
# ------------------------------------------------------------------------------
semua_data <- list()

for (bln in list_bulan) {
  path_raw <- file.path(base_path, target_thn, bln, "Data_Raw")
  files    <- list.files(path = path_raw, pattern = "\\.txt$", full.names = TRUE)
  
  if(length(files) == 0) {
    message("Data tidak ditemukan untuk: ", bln)
    next
  }
  
  # Load & Transform data
  df <- map_df(files, ~fread(.x, sep="\t", fill=TRUE, select=c("PROVINSI", "KABUPATEN", "KEPERCAYAAN", "TANGGAL(WIB)", "BUJUR", "LINTANG"))) %>%
    filter(PROVINSI == "SUMATERA UTARA", KEPERCAYAAN %in% c(8, 9)) %>%
    mutate(
      KABUPATEN = str_to_title(str_trim(gsub("(?i)Kabupaten\\s+|Kab\\.\\s+", "", KABUPATEN))),
      Tanggal   = as.Date(`TANGGAL(WIB)`),
      Kategori  = factor(ifelse(KEPERCAYAAN == 8, "Sedang / Medium", "Tinggi / High")),
      # Mengambil bagian nama bulan saja untuk label
      Bulan_Label = toupper(gsub("\\d+_", "", bln))
    )
  
  semua_data[[bln]] <- df
  
  # Export Excel (3 Sheet)
  rekap_harian <- df %>% group_by(KABUPATEN, Tanggal) %>% summarise(Jumlah = n(), .groups = "drop") %>%
    pivot_wider(names_from = Tanggal, values_from = Jumlah, values_fill = 0)
  
  rekap_bulanan <- df %>% group_by(KABUPATEN) %>% summarise(Total = n(), .groups = "drop")
  
  write.xlsx(list(Rekap_Harian = rekap_harian, Rekap_Bulanan = rekap_bulanan, Data_Detail = df),
             file.path(path_output, paste0("Laporan_Hotspot_", bln, ".xlsx")))
}

# 3. VISUALISASI PETA 3 BULAN
# ------------------------------------------------------------------------------
df_peta <- bind_rows(semua_data) %>%
  mutate(Bulan_Label = factor(Bulan_Label, levels = c("APRIL", "MEI", "JUNI")))

p_final <- ggplot() +
  geom_sf(data = p_kab, fill = "white", color = "#4d4d4d", linewidth = 0.2) +
  geom_sf(data = p_dan, fill = "#abd9e8", color = "#7ba7c2", linewidth = 0.2) +
  geom_sf(data = st_as_sf(df_peta, coords = c("BUJUR", "LINTANG"), crs = 4326), 
          aes(fill = Kategori, size = Kategori), shape = 21, color = "black", stroke = 0.2, alpha = 0.8) +
  scale_fill_manual(values = c("Sedang / Medium" = "#FFD700", "Tinggi / High" = "#FF0000")) +
  scale_size_manual(values = c("Sedang / Medium" = 3.5, "Tinggi / High" = 2.0)) +
  facet_wrap(~Bulan_Label, ncol = 3) +
  coord_sf(xlim = c(97.0, 100.5), ylim = c(-0.5, 4.5), expand = FALSE) +
  labs(title = "PETA MONITORING HOTSPOT SUMATERA UTARA",
       subtitle = "Analisis Spasial Periode April - Juni 2026",
       caption = "Sumber: Data Satelit Himawari-8/9") +
  theme_minimal() +
  theme(panel.background = element_rect(fill = "white", color = "black"),
        panel.grid = element_line(color = "gray90", linetype = "dashed"),
        strip.text = element_text(face = "bold", size = 12),
        legend.position = "bottom")

ggsave(file.path(path_output, "Peta_Hotspot_April_Juni_2026.png"), p_final, width = 12, height = 7, dpi = 300)

message("--- SELESAI: LAPORAN EXCEL & PETA PERIODE APRIL - JUNI TELAH DIBUAT ---")








# 1. FILTER DATA KHUSUS JUNI
# ------------------------------------------------------------------------------
# Mengambil data bulan Juni dari objek semua_data yang sudah diproses
df_juni <- semua_data[["06_JUNI"]] 

# 2. VISUALISASI PETA KHUSUS JUNI (FORMAT A4)
# ------------------------------------------------------------------------------
p_juni <- ggplot() +
  geom_sf(data = p_kab, fill = "white", color = "#4d4d4d", linewidth = 0.2) +
  geom_sf(data = p_dan, fill = "#abd9e8", color = "#7ba7c2", linewidth = 0.2) +
  geom_sf(data = st_as_sf(df_juni, coords = c("BUJUR", "LINTANG"), crs = 4326), 
          aes(fill = Kategori, size = Kategori), shape = 21, color = "black", stroke = 0.2, alpha = 0.8) +
  scale_fill_manual(values = c("Sedang / Medium" = "#FFD700", "Tinggi / High" = "#FF0000")) +
  scale_size_manual(values = c("Sedang / Medium" = 3.5, "Tinggi / High" = 2.0)) +
  coord_sf(xlim = c(97.0, 100.5), ylim = c(-0.5, 4.5), expand = FALSE) +
  labs(title = "PETA MONITORING HOTSPOT SUMATERA UTARA",
       subtitle = "Periode: Juni 2026",
       caption = "Sumber: Data Satelit Himawari-8/9") +
  theme_minimal() +
  theme(panel.background = element_rect(fill = "white", color = "black"),
        panel.grid = element_line(color = "gray90", linetype = "dashed"),
        plot.title = element_text(face = "bold", size = 16),
        legend.position = "bottom")

# 3. SAVE DENGAN DIMENSI A4 (8.27 x 11.69 inci)
# ------------------------------------------------------------------------------
ggsave(file.path(path_output, "Peta_Hotspot_Juni_2026_A4.png"), 
       p_juni, width = 8.27, height = 11.69, dpi = 300)

message("--- PETA BULAN JUNI FORMAT A4 BERHASIL DIBUAT ---")










# ==============================================================================
# SCRIPT FINAL: PETA HOTSPOT 3 HARI (3 PANEL KONSISTEN) - A4 LANDSCAPE
# ==============================================================================

library(tidyverse)
library(sf)
library(data.table)

# 1. INPUT MANUAL (Ubah tanggal di sini)
# ------------------------------------------------------------------------------
target_tgl_mulai <- as.Date("2026-06-14")
target_tgl_akhir <- as.Date("2026-06-16")
folder_bulan     <- "06_Juni" 

# 2. SETUP DIREKTORI
base_path    <- "D:/Hotspot"
target_thn   <- "2026"
path_raw     <- file.path(base_path, target_thn, folder_bulan, "Data_Raw")
path_output  <- file.path(base_path, target_thn, "Output_Final")
shp_master   <- "D:/Hotspot/SHP_Master"

if(!dir.exists(path_output)) dir.create(path_output, recursive = TRUE)

# 3. FUNGSI LOAD SHP & PROSES DATA
# ------------------------------------------------------------------------------
load_shp_safe <- function(f) {
  s <- st_read(file.path(shp_master, f), quiet = TRUE)
  if (is.na(st_crs(s))) st_set_crs(s, 4326) else st_transform(s, 4326)
}
p_kab <- load_shp_safe("kabupaten_sumut.shp")
p_dan <- load_shp_safe("danau_toba.shp")

# Baca dan bersihkan data
files_juni <- list.files(path = path_raw, pattern = "\\.txt$", full.names = TRUE)
df_real <- map_df(files_juni, ~fread(.x, sep="\t", fill=TRUE)) %>%
  as_tibble() %>%
  mutate(
    PROVINSI = str_trim(PROVINSI),
    Tanggal  = as.Date(`TANGGAL(WIB)`),
    Kategori = factor(ifelse(KEPERCAYAAN == 8, "Sedang / Medium", "Tinggi / High"), 
                      levels = c("Sedang / Medium", "Tinggi / High"))
  ) %>%
  filter(PROVINSI == "SUMATERA UTARA" & KEPERCAYAAN %in% c(8, 9)) %>%
  filter(Tanggal >= target_tgl_mulai & Tanggal <= target_tgl_akhir)

# 4. KERANGKA DATA (MEMAKSA 3 PANEL)
# ------------------------------------------------------------------------------
tgl_target <- seq(target_tgl_mulai, target_tgl_akhir, by = "day")
df_final <- tibble(Tanggal = tgl_target) %>%
  left_join(df_real, by = "Tanggal")

# 5. VISUALISASI
# ------------------------------------------------------------------------------
# Siapkan data titik untuk menghindari warning NA
df_titik <- df_final %>% filter(!is.na(BUJUR))

p_3hari <- ggplot(data = df_final) + 
  # Base Map
  geom_sf(data = p_kab, fill = "white", color = "#4d4d4d", linewidth = 0.2, inherit.aes = FALSE) +
  geom_sf(data = p_dan, fill = "#abd9e8", color = "#7ba7c2", linewidth = 0.2, inherit.aes = FALSE) +
  
  # Conditional Layer Hotspot (hanya jika data ada)
  {if(nrow(df_titik) > 0) geom_sf(data = st_as_sf(df_titik, coords = c("BUJUR", "LINTANG"), crs = 4326), 
                                  aes(fill = Kategori, size = Kategori), shape = 21, color = "black", 
                                  stroke = 0.2, alpha = 0.8, inherit.aes = FALSE)} +
  
  scale_fill_manual(values = c("Sedang / Medium" = "#FFD700", "Tinggi / High" = "#FF0000"), drop = FALSE) +
  scale_size_manual(values = c("Sedang / Medium" = 3.5, "Tinggi / High" = 2.0), drop = FALSE) +
  
  # Faceting: Menggunakan tanggal agar muncul 3 panel
  facet_wrap(~Tanggal, ncol = 3) + 
  
  # Kunci koordinat agar tidak error saat data kosong
  coord_sf(xlim = c(97.0, 100.5), ylim = c(-0.5, 4.5), expand = FALSE) +
  
  labs(title = "PETA MONITORING HOTSPOT SUMATERA UTARA",
       subtitle = paste("Periode:", format(target_tgl_mulai, "%d %b"), "-", format(target_tgl_akhir, "%d %b %Y")),
       caption = "Sumber: Data Satelit Himawari-8/9") +
  theme_minimal() +
  theme(strip.text = element_text(face = "bold", size = 14),
        legend.position = "bottom")

# 6. SIMPAN
ggsave(file.path(path_output, "Peta_Hotspot_3Hari_Final.png"), 
       p_3hari, width = 11.69, height = 8.27, dpi = 300)

message("--- PETA BERHASIL DIBUAT ---")