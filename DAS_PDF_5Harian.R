# ==============================================================================
# SCRIPT MASTER: PDF MULTIPAGE PER DAS DENGAN 3 PANEL (OPTIMASI ZOOM & LABEL)
# ==============================================================================

# --- 1. LOAD LIBRARIES ---
suppressPackageStartupMessages({
  library(sf)
  library(readxl)
  library(ggplot2)
  library(ggspatial)
  library(dplyr)
  library(tidyr)
  library(stringr)
  library(ggrepel)
  library(forcats)
  library(lubridate)
  library(rosm)
})

# --- 2. PENGATURAN TANGGAL & PATH FILE ---
tgl_otomatis   <- "2026-06-16" 
tgl_ref        <- as.Date(tgl_otomatis)
folder_tanggal <- format(tgl_ref, "%d%b%y")

path_shp       <- "D:/Cuhar/SHP_Master/"
path_master    <- "D:/Cuhar/Daftar Stasiun.xlsx"

# --- 3. PENGATURAN WARNA & UKURAN LEGENDA ---
warna_palet <- c("No Rain" = "white", "0-1" = "#C1F3FF", "1-5" = "#85D4FF", 
                 "5-10" = "#4E84FF", "10-25" = "#2219FF", "25-50" = "green", 
                 "50-100" = "yellow", ">100" = "red", "No Data" = "#E0E0E0")

ukuran_legenda <- c("No Rain" = 1.5, "0-1" = 2.0, "1-5" = 2.5, "5-10" = 3.0, 
                    "10-25" = 3.5, "25-50" = 4.5, "50-100" = 5.5, ">100" = 7.0, "No Data" = 3.0)

# --- 4. LOAD DATA SPASIAL & MASTER STASIUN ---
message("Membaca data spasial dan Master Stasiun...")
peta_sumut <- read_sf(paste0(path_shp, "DAS Sumut.shp")) %>% st_set_crs(4326)
danau_toba <- read_sf(paste0(path_shp, "danau_toba.shp")) %>% st_set_crs(4326)
sungai     <- read_sf(paste0(path_shp, "RIV_SUMUT_CLIP.shp")) %>% st_set_crs(4326)

master_stasiun <- suppressMessages(read_excel(path_master))
if("nama" %in% names(master_stasiun) && !("Stasiun" %in% names(master_stasiun))) {
  master_stasiun <- master_stasiun %>% rename(Stasiun = nama)
}

# --- 5. FUNGSI AKUMULASI DATA (1, 3, 5 HARI) ---
get_accumulated_data <- function(tgl_mulai, tgl_akhir) {
  rentang <- seq(as.Date(tgl_mulai), as.Date(tgl_akhir), by="day")
  
  list_data <- lapply(rentang, function(t) {
    folder_t <- format(t, "%d%b%y")
    path <- paste0("D:/Cuhar/", folder_t, "/REKAP_Curah_Hujan_", t, ".xlsx")
    if(file.exists(path)) suppressMessages(read_excel(path)) else NULL
  })
  
  bind_rows(list_data) %>%
    group_by(id) %>%
    summarise(total = sum(as.numeric(RR_Maks_Harian), na.rm = TRUE), .groups = 'drop') %>%
    left_join(master_stasiun, by = "id") %>%
    filter(!is.na(latitude), !is.na(longitude))
}

# Label Tanggal Dinamis
lbl_1 <- paste0("RR 1 Hari\n(", format(tgl_ref, "%d-%m-%Y"), ")")
lbl_3 <- paste0("RR 3 Hari\n(", format(tgl_ref - 2, "%d-%m-%Y"), " s.d ", format(tgl_ref, "%d-%m-%Y"), ")")
lbl_5 <- paste0("RR 5 Hari\n(", format(tgl_ref - 4, "%d-%m-%Y"), " s.d ", format(tgl_ref, "%d-%m-%Y"), ")")

message("Menghitung akumulasi curah hujan harian...")
rr1 <- get_accumulated_data(tgl_ref, tgl_ref) %>% mutate(Index = lbl_1)
rr3 <- get_accumulated_data(tgl_ref - 2, tgl_ref) %>% mutate(Index = lbl_3)
rr5 <- get_accumulated_data(tgl_ref - 4, tgl_ref) %>% mutate(Index = lbl_5)

# --- 6. PENGGABUNGAN DATA & KLASIFIKASI ---
data_combined <- bind_rows(rr1, rr3, rr5) %>%
  mutate(
    kriteria = cut(total, breaks = c(-Inf, 0, 1, 5, 10, 25, 50, 100, Inf),
                   labels = c("No Rain", "0-1", "1-5", "5-10", "10-25", "25-50", "50-100", ">100"),
                   include.lowest = TRUE),
    kriteria = factor(kriteria, levels = names(warna_palet)),
    Index = factor(Index, levels = c(lbl_1, lbl_3, lbl_5))
  )

stasiun_sf <- st_as_sf(data_combined, coords = c("longitude", "latitude"), crs = 4326, remove = FALSE)

# --- 7. SPATIAL JOIN DENGAN DAS ---
message("Melakukan Spatial Join antara Stasiun dan DAS...")
kolom_nama_das <- "nama_da" 
stasiun_das <- st_join(stasiun_sf, peta_sumut, join = st_intersects)

if (!(kolom_nama_das %in% names(stasiun_das))) stop(paste("Error: Kolom", kolom_nama_das, "TIDAK DITEMUKAN di shapefile DAS!"))

stasiun_das <- stasiun_das[!is.na(stasiun_das[[kolom_nama_das]]), ]
daftar_das_aktif <- unique(stasiun_das[[kolom_nama_das]])
jumlah_das <- length(daftar_das_aktif)

if(jumlah_das == 0) stop("Tidak ada stasiun yang masuk ke dalam poligon DAS.")

# --- 8. PENGATURAN FOLDER & PDF OUTPUT ---
path_output <- paste0("D:/Cuhar/", folder_tanggal, "/Plot/")
if (!dir.exists(path_output)) dir.create(path_output, recursive = TRUE)

nama_file_pdf <- paste0(path_output, "Monitoring_3in1_DAS_", folder_tanggal, ".pdf")
pdf(file = nama_file_pdf, width = 11.69, height = 8.27) 

# --- 9. LOOPING CETAK 3 PANEL PER DAS (DENGAN SUPER ZOOM & LABEL CANGGIH) ---
for (i in seq_along(daftar_das_aktif)) {
  nama_das_sekarang <- daftar_das_aktif[i]
  message(sprintf("Mencetak halaman %02d/%02d: DAS %s", i, jumlah_das, nama_das_sekarang))
  
  das_polygon  <- peta_sumut[peta_sumut[[kolom_nama_das]] == nama_das_sekarang, ]
  stasiun_plot <- stasiun_das[stasiun_das[[kolom_nama_das]] == nama_das_sekarang, ]
  sungai_clip  <- suppressWarnings(st_intersection(sungai, st_geometry(das_polygon)))
  
  # --- LOGIKA SUPER ZOOM (MENGHITUNG MARGIN BOUNDING BOX) ---
  bbox <- st_bbox(das_polygon)
  x_range <- bbox["xmax"] - bbox["xmin"]
  y_range <- bbox["ymax"] - bbox["ymin"]
  
  # Memberikan margin/padding 15% di sekitar DAS agar tidak menabrak bingkai
  margin_x <- x_range * 0.15 
  margin_y <- y_range * 0.15
  
  xlims <- c(bbox["xmin"] - margin_x, bbox["xmax"] + margin_x)
  ylims <- c(bbox["ymin"] - margin_y, bbox["ymax"] + margin_y)
  
  p <- ggplot() +
    # Peta Dasar OSM (zoomin = 0 membuat rosm otomatis mencari resolusi terbaik)
    annotation_map_tile(type = "osm", zoomin = 0, alpha = 0.5) +
    
    # Layer Shapefile (Garis DAS Dipertebal menjadi 1.2)
    geom_sf(data = das_polygon, fill = alpha("#F8F9F9", 0.3), color = "black", linewidth = 1.2) +
    geom_sf(data = sungai_clip, color = "#2980B9", linewidth = 0.5, alpha = 0.8) +
    geom_sf(data = danau_toba, fill = "#A2D2FF", alpha = 0.5, color = "#5FA8D3", linewidth = 0.2) +
    
    # Layer Titik Stasiun
    geom_sf(data = stasiun_plot, aes(fill = kriteria, size = total), 
            shape = 21, color = "black", stroke = 0.7, alpha = 0.95) +
    
    # --- LOGIKA LABEL CERDAS (MENGUNCI KOORDINAT SF) ---
    geom_text_repel(
      data = stasiun_plot, 
      aes(label = Stasiun, geometry = geometry), 
      stat = "sf_coordinates", # Wajib digunakan untuk data spasial di dalam facet
      size = 3.5, fontface = "bold", color = "black", 
      bg.color = "white", bg.r = 0.15, 
      box.padding = 0.7, point.padding = 0.4,
      segment.color = "black", segment.size = 0.5,
      min.segment.length = 0, force = 5
    ) +
    
    facet_wrap(~Index, ncol = 3) +
    
    # Skala Legenda
    scale_size_continuous(range = c(4.0, 10.0), guide = "none") +  
    scale_fill_manual(values = warna_palet, name = "Akumulasi\nCurah Hujan (mm)", drop = FALSE,
                      guide = guide_legend(override.aes = list(size = unname(ukuran_legenda)))) +
    
    # --- KUNCI ZOOM: expand = FALSE mematikan padding liar bawaan ggplot ---
    coord_sf(xlim = xlims, ylim = ylims, crs = 4326, expand = FALSE) +
    
    labs(title = paste("MONITORING AKUMULASI CURAH HUJAN - DAS", toupper(nama_das_sekarang)),
         subtitle = paste("Analisis Spasial 1-Hari, 3-Hari, dan 5-Hari hingga", format(tgl_ref, "%d %B %Y")),
         caption = "Diolah: Observer Stasiun 96041 Medan") +
    
    theme_minimal() +
    theme(
      strip.text = element_text(face = "bold", size = 12, margin = margin(b = 10)),
      plot.title = element_text(face = "bold", size = 18, hjust = 0.5),
      plot.subtitle = element_text(size = 13, hjust = 0.5, margin = margin(b = 15)),
      legend.position = "bottom",
      legend.title = element_text(face = "bold"),
      panel.background = element_rect(fill = "#EBF5FB", color = NA),
      panel.border = element_rect(color = "black", fill = NA, linewidth = 0.8),
      panel.grid.major = element_line(color = "white", linetype = "dashed", linewidth = 0.4)
    )
  
  print(p)
}

dev.off() 

message("\n=======================================================")
message("PROSES SELESAI! Laporan PDF 3-in-1 Super Zoom per DAS siap.")
message("Lokasi: ", nama_file_pdf)
message("=======================================================")