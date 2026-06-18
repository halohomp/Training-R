# ==============================================================================
# SCRIPT UTUH: MONITORING HOTSPOT SUMUT - TOTAL AUTOMATION (EXCEL & PETA)
# ==============================================================================

library(RCurl)
library(tidyverse)
library(sf)
library(openxlsx)
library(data.table)

# 1. PARAMETER INPUT
# ------------------------------------------------------------------------------
target_thn   <- "2026"
target_bln   <- "06"       
target_nama  <- "Juni"     
base_path    <- "D:/Hotspot"

# 2. SETUP DIREKTORI
# ------------------------------------------------------------------------------
path_raw    <- file.path(base_path, target_thn, paste0(target_bln, "_", target_nama), "Data_Raw")
path_output <- file.path(base_path, target_thn, paste0(target_bln, "_", target_nama), "Output")
shp_master  <- "D:/Hotspot/SHP_Master"

if(!dir.exists(path_raw)) dir.create(path_raw, recursive = TRUE)
if(!dir.exists(path_output)) dir.create(path_output, recursive = TRUE)

setwd(path_raw)
user_ftp <- "ksppc"; pass_ftp <- "ksppc!@#"
ftp_base_url <- paste0("ftp://202.90.199.64/himawari6/Hotspot/data/", target_thn, "/", target_bln, "/")

# 3. DOWNLOAD DATA SATELLITE
# ------------------------------------------------------------------------------
tgl_awal  <- as.Date(paste0(target_thn, "-", target_bln, "-01"))
tgl_akhir <- seq(tgl_awal, length = 2, by = "months")[2] - 1
if (tgl_akhir > Sys.Date()) tgl_akhir <- Sys.Date()
tanggal_list <- seq(tgl_awal, tgl_akhir, by="day")

for (i in seq_along(tanggal_list)) {
  hari_s <- format(tanggal_list[i], "%d")
  nama_f <- paste0("Hotspot_", format(tanggal_list[i], "%Y%m%d"), ".txt")
  url_f  <- paste0(ftp_base_url, hari_s, "/", nama_f)
  dest_f <- file.path(path_raw, nama_f)
  
  if (!file.exists(dest_f)) {
    tryCatch({
      bin_data <- getBinaryURL(url_f, userpwd = paste0(user_ftp, ":", pass_ftp), 
                               ftp.use.epsv = FALSE, timeout = 20)
      writeBin(bin_data, dest_f)
    }, error = function(e) { message("Skip: ", nama_f) })
  }
}

# 4. LOAD SHAPEFILE
# ------------------------------------------------------------------------------
load_shp <- function(f) {
  s <- st_read(file.path(shp_master, f), quiet = TRUE)
  if (is.na(st_crs(s))) s <- st_set_crs(s, 4326)
  return(st_transform(s, 4326))
}
p_kab <- load_shp("kabupaten_sumut.shp")
p_dan <- load_shp("danau_toba.shp")
p_baw <- load_shp("Peta_Bawil1.shp")

# 5. TABULASI & PEMROSESAN DATA
# ------------------------------------------------------------------------------
list_file <- list.files(path = path_raw, pattern = "\\.txt$", full.names = TRUE)
if(length(list_file) == 0) stop("Data raw tidak ditemukan!")

sumut_df <- list_file %>%
  map_df(~fread(.x, sep="\t", fill=TRUE, select=c("PROVINSI", "KABUPATEN", "KEPERCAYAAN", "TANGGAL(WIB)", "BUJUR", "LINTANG"))) %>%
  filter(PROVINSI == "SUMATERA UTARA", KEPERCAYAAN %in% c(8, 9)) %>%
  mutate(
    KABUPATEN = str_to_title(str_trim(KABUPATEN)),
    KABUPATEN = str_remove(KABUPATEN, "(?i)Kabupaten\\s+|Kab\\.\\s+"),
    Tanggal   = as.Date(`TANGGAL(WIB)`),
    Kategori  = case_when(KEPERCAYAAN == 8 ~ "Sedang / Medium", KEPERCAYAAN == 9 ~ "Tinggi / High")
  )

# 6. PENYIAPAN LAPORAN EXCEL (3 SHEET)
# ------------------------------------------------------------------------------
rekap_harian <- sumut_df %>%
  group_by(KABUPATEN, Tanggal) %>%
  summarise(Jumlah = n(), .groups = "drop") %>%
  tidyr::complete(KABUPATEN = unique(p_kab$KABUPATEN), Tanggal = tanggal_list, fill = list(Jumlah = 0)) %>%
  tidyr::pivot_wider(names_from = Tanggal, values_from = Jumlah) %>%
  rowwise() %>%
  mutate(Total_Harian = sum(c_across(where(is.numeric)), na.rm = TRUE)) %>%
  arrange(desc(Total_Harian))

rekap_bulanan <- sumut_df %>%
  group_by(KABUPATEN) %>%
  summarise(Total_Hotspot = n(), .groups = "drop") %>%
  arrange(desc(Total_Hotspot))

list_excel <- list(
  Rekap_Harian = rekap_harian,
  Rekap_Bulanan = rekap_bulanan,
  Data_Detail = sumut_df
)

write.xlsx(list_excel, 
           file.path(path_output, paste0("Laporan_Hotspot_Sumut_", target_nama, "_", target_thn, ".xlsx")), 
           overwrite = TRUE)

# 7. PETA AKUMULASI BULANAN
# ------------------------------------------------------------------------------
hotspot_akumulasi_sf <- sumut_df %>%
  filter(!is.na(BUJUR), !is.na(LINTANG)) %>%
  st_as_sf(coords = c("BUJUR", "LINTANG"), crs = 4326)

p_akumulasi <- ggplot() +
  geom_sf(data = p_baw, fill = "#99cc99", color = "#8a8a8a", linewidth = 0.1) +
  geom_sf(data = p_kab, fill = "white", color = "#4d4d4d", linewidth = 0.3) +
  geom_sf(data = p_dan, fill = "#abd9e8", color = "#7ba7c2", linewidth = 0.3) +
  geom_sf(data = hotspot_akumulasi_sf, aes(color = Kategori), size = 2, alpha = 0.6) +
  scale_color_manual(values = c("Sedang / Medium" = "#FFD700", "Tinggi / High" = "#FF0000")) +
  coord_sf(xlim = c(97.0, 100.5), ylim = c(-0.5, 4.5), expand = FALSE) +
  labs(title = paste("AKUMULASI HOTSPOT SUMATERA UTARA -", toupper(target_nama), target_thn),
       subtitle = paste("Total Kejadian:", nrow(sumut_df), "Titik Hotspot"),
       caption = "Sumber: Data Satelit Himawari-8/9") +
  theme_minimal() +
  theme(panel.background = element_rect(fill = "#a6dcef", color = NA),
        panel.grid = element_blank(), axis.text = element_blank(),
        legend.position = "bottom", plot.title = element_text(face = "bold", size = 14))

ggsave(file.path(path_output, paste0("Peta_Akumulasi_", target_nama, "_", target_thn, ".png")), 
       p_akumulasi, width = 8, height = 9, dpi = 300)

message("--- SELESAI: 3 SHEET EXCEL & PETA AKUMULASI BERHASIL DIBUAT ---")