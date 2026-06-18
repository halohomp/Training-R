# ==============================================================================
# SCRIPT VISUALISASI GANDA: 
# 1. PERBANDINGAN WINDROSE (AVG VS MAX) PER 3 JAM
# 2. TIMESERIES KECEPATAN ANGIN (AVG VS MAX) HARIAN
# Sumber Data: Hasil Download AWS/ARG & Master Stasiun
# ==============================================================================

# =====================================================================
# 1. LOAD LIBRARIES
# =====================================================================
suppressPackageStartupMessages({
  library(readxl)     
  library(dplyr)      
  library(ggplot2)    
  library(lubridate)  
  library(tidyr)      
  library(scales)     
  library(stringr)
  library(RColorBrewer)
})

# =====================================================================
# 2. PENGATURAN TANGGAL & DIREKTORI
# =====================================================================
tgl_otomatis <- "2026-06-16"
tgl_ref      <- as.Date(tgl_otomatis)

# Mengatur bahasa kalender 
Sys.setlocale("LC_TIME", "Indonesian")
tanggal_teks <- format(tgl_ref, "%d %B %Y")

Sys.setlocale("LC_TIME", "English")
folder_tanggal <- format(tgl_ref, "%d%b%y")
Sys.setlocale("LC_TIME", "Indonesian")

# Path folder input dan output
folder_path       <- paste0("D:/Cuhar/", folder_tanggal)
folder_windrose   <- file.path(folder_path, "Plot_Perbandingan")
folder_timeseries <- file.path(folder_path, "Plot_Timeseries")

# Buat folder jika belum ada
if (!dir.exists(folder_windrose)) dir.create(folder_windrose, recursive = TRUE)
if (!dir.exists(folder_timeseries)) dir.create(folder_timeseries, recursive = TRUE)

path_master <- "D:/Cuhar/Daftar Stasiun.xlsx"

# Parameter Estetika Windrose
level_arah <- c("N", "NE", "E", "SE", "S", "SW", "W", "NW")
level_kecepatan <- c("< 2", "2 - 4", "4 - 6", "6 - 8", "8 - 10", 
                     "10 - 12", "12 - 14", "14 - 16", "16 - 18", "18 - 20", "> 20")
warna_windrose <- colorRampPalette(rev(brewer.pal(11, "Spectral")))(11)
names(warna_windrose) <- level_kecepatan 

urutan_blok <- c("07:00 - 10:00", "10:00 - 13:00", "13:00 - 16:00", 
                 "16:00 - 19:00", "19:00 - 22:00", "22:00 - 01:00", 
                 "01:00 - 04:00", "04:00 - 07:00")

# =====================================================================
# 3. LOAD MASTER STASIUN & PENGUMPULAN DATA
# =====================================================================
message("Membaca Master Stasiun dan mengumpulkan data unduhan...")
master_stasiun <- suppressMessages(read_excel(path_master))
if("nama" %in% names(master_stasiun) && !("Stasiun" %in% names(master_stasiun))) {
  master_stasiun <- master_stasiun %>% rename(Stasiun = nama)
}

all_wind_data <- data.frame()

for (nama_stasiun in master_stasiun$Stasiun) {
  file_path <- file.path(folder_path, paste0(nama_stasiun, ".xlsx"))
  
  if(file.exists(file_path)) {
    tmp <- tryCatch({
      df <- suppressMessages(read_excel(file_path))
      names(df) <- tolower(names(df)) 
      
      if ("tanggal" %in% names(df) && "wd_avg" %in% names(df) && "ws_avg" %in% names(df) && "ws_max" %in% names(df)) {
        data.frame(
          Stasiun = nama_stasiun,
          Tanggal = as.character(df$tanggal),
          wd_avg  = as.numeric(df$wd_avg),
          ws_avg  = as.numeric(df$ws_avg),
          ws_max  = as.numeric(df$ws_max),
          stringsAsFactors = FALSE
        )
      } else { NULL }
    }, error = function(e) NULL)
    
    if (!is.null(tmp)) all_wind_data <- bind_rows(all_wind_data, tmp)
  }
}

if(nrow(all_wind_data) == 0) stop("GAGAL: Tidak ada data valid yang berhasil dibaca dari folder.")

# =====================================================================
# 4. PRA-PEMROSESAN DATA MASTER
# =====================================================================
data_base <- all_wind_data %>%
  filter(!is.na(wd_avg) & !is.na(ws_avg) & !is.na(ws_max)) %>%
  mutate(
    Tanggal_Clean = str_remove(Tanggal, "\\+00"),
    Waktu_UTC = ymd_hms(Tanggal_Clean, tz = "UTC"),
    Waktu_WIB = with_tz(Waktu_UTC, tzone = "Asia/Jakarta"),
    Tanggal_WIB = as.Date(Waktu_WIB)
  ) %>%
  filter(Tanggal_WIB == tgl_ref) %>% # Mengunci di tanggal yang di-request
  mutate(
    Jam = hour(Waktu_WIB),
    Blok_Hitung = (((Jam - 7) %% 24) %/% 3) * 3 + 7,
    Blok_Mulai = Blok_Hitung %% 24,
    Blok_Selesai = (Blok_Mulai + 3) %% 24,
    Label_Blok = sprintf("%02d:00 - %02d:00", Blok_Mulai, Blok_Selesai),
    WD_shifted = (wd_avg + 22.5) %% 360,
    Arah_Angin = factor(cut(WD_shifted, breaks = seq(0, 360, by = 45), right = FALSE, labels = level_arah), levels = level_arah)
  )

stasiun_tersedia <- unique(data_base$Stasiun)

# =====================================================================
# 5. OUTPUT 1: PEMBUATAN GRAFIK WINDROSE PERBANDINGAN (FACET 2 KOLOM)
# =====================================================================
message("\n[PROSES 1/2] Membuat Grafik Windrose Perbandingan (Rata-rata vs Max)...")

data_windrose <- data_base %>%
  pivot_longer(cols = c(ws_avg, ws_max), names_to = "Parameter_Angin", values_to = "Nilai_Kecepatan") %>%
  mutate(
    Parameter_Angin = factor(recode(Parameter_Angin, "ws_avg" = "Angin Rata-Rata (ws_avg)", "ws_max" = "Angin Maksimum (ws_max)"),
                             levels = c("Angin Rata-Rata (ws_avg)", "Angin Maksimum (ws_max)")),
    Kecepatan_Bin = factor(cut(Nilai_Kecepatan, breaks = c(-Inf, 2, 4, 6, 8, 10, 12, 14, 16, 18, 20, Inf), labels = level_kecepatan), levels = level_kecepatan)
  )

total_windrose <- 0
for (nama_stasiun in stasiun_tersedia) {
  data_stasiun_spesifik <- data_windrose %>% filter(Stasiun == nama_stasiun)
  
  for (blok_jam in urutan_blok) {
    data_plot_wr <- data_stasiun_spesifik %>%
      filter(Label_Blok == blok_jam) %>%
      group_by(Parameter_Angin) %>%
      count(Arah_Angin, Kecepatan_Bin, .drop = FALSE) %>%
      mutate(Persentase = ifelse(is.na(n / sum(n)), 0, (n / sum(n)) * 100)) %>%
      ungroup()
    
    if(sum(data_plot_wr$n) == 0) next
    
    nilai_max <- max(data_plot_wr$Persentase, na.rm = TRUE)
    batas_maks_dinamis <- ifelse(nilai_max == 0 || is.na(nilai_max), 10, (floor(nilai_max / 10) + 1) * 10)
    
    p_comp <- ggplot(data_plot_wr, aes(x = Arah_Angin, y = Persentase, fill = Kecepatan_Bin)) +
      geom_bar(stat = "identity", width = 0.9, color = "black", linewidth = 0.1) + 
      coord_polar(theta = "x", start = -pi/8) + 
      scale_fill_manual(values = warna_windrose, name = "Kecepatan\nAngin (m/s)", drop = FALSE) +
      scale_y_continuous(limits = c(0, batas_maks_dinamis), breaks = seq(0, batas_maks_dinamis, by = 10)) +
      geom_label(data = data.frame(y = seq(10, batas_maks_dinamis, by = 10)), 
                 aes(x = 1.5, y = y, label = paste0(y, "%")), 
                 inherit.aes = FALSE, size = 2.5, fontface = "bold", color = "black",
                 fill = alpha("white", 0.7), linewidth = 0, label.padding = unit(0.1, "lines")) +
      facet_wrap(~Parameter_Angin, ncol = 2) +
      labs(title = paste("Perbandingan Wind Rose Stasiun", toupper(nama_stasiun)),
           subtitle = paste("Tanggal:", tanggal_teks, "| Periode Waktu:", blok_jam, "WIB"),
           x = NULL, y = NULL) +
      theme_minimal() +
      theme(
        plot.title = element_text(face = "bold", size = 16, hjust = 0.5),
        plot.subtitle = element_text(size = 12, hjust = 0.5, color = "#2C3E50", margin = margin(b=15)),
        strip.text = element_text(face = "bold", size = 13, color = "white"),
        strip.background = element_rect(fill = "#2C3E50", color = NA),
        axis.text.x = element_text(size = 9, face = "bold", color = "black"),
        axis.text.y = element_blank(),
        panel.spacing = unit(2, "lines"),
        panel.grid.major = element_line(color = "gray60", linetype = "solid", linewidth = 0.2), 
        legend.position = "right",
        legend.title = element_text(face = "bold", size = 11),
        legend.text = element_text(size = 10),
        legend.background = element_rect(fill = "white", color = "gray80")
      )
    
    nama_stasiun_clean <- str_replace_all(nama_stasiun, " ", "_")
    nama_file_bersih <- str_replace_all(blok_jam, " - ", "_")
    nama_file_bersih <- str_replace_all(nama_file_bersih, ":", "")
    lokasi_simpan <- file.path(folder_windrose, paste0("Comp_Windrose_", nama_stasiun_clean, "_", nama_file_bersih, ".png"))
    
    ggsave(lokasi_simpan, plot = p_comp, width = 14, height = 8, dpi = 300)
    total_windrose <- total_windrose + 1
  }
}

# =====================================================================
# 6. OUTPUT 2: PEMBUATAN GRAFIK TIMESERIES (GARIS RATA-RATA VS MAX)
# =====================================================================
message("\n[PROSES 2/2] Membuat Grafik Timeseries Garis (Rata-rata vs Max)...")

data_timeseries <- data_base %>%
  pivot_longer(cols = c(ws_avg, ws_max), names_to = "Parameter", values_to = "Kecepatan") %>%
  mutate(
    Parameter = factor(
      recode(Parameter, "ws_avg" = "Rata-rata (ws_avg)", "ws_max" = "Maksimum (ws_max)"),
      levels = c("Maksimum (ws_max)", "Rata-rata (ws_avg)")
    )
  )

warna_garis <- c("Maksimum (ws_max)" = "#E74C3C", "Rata-rata (ws_avg)" = "#2980B9")
total_timeseries <- 0

for (nama_stasiun in stasiun_tersedia) {
  data_plot_ts <- data_timeseries %>% filter(Stasiun == nama_stasiun)
  
  if(nrow(data_plot_ts) == 0) next
  
  p_line_clean <- ggplot(data_plot_ts, aes(x = Waktu_WIB, y = Kecepatan, color = Parameter, group = Parameter)) +
    geom_ribbon(data = data_plot_ts %>% pivot_wider(names_from = Parameter, values_from = Kecepatan),
                aes(x = Waktu_WIB, ymin = `Rata-rata (ws_avg)`, ymax = `Maksimum (ws_max)`),
                inherit.aes = FALSE, fill = "gray80", alpha = 0.3) +
    geom_line(linewidth = 1.0) +
    scale_y_continuous(limits = c(0, max(data_plot_ts$Kecepatan, na.rm = TRUE) + 2), 
                       breaks = pretty_breaks(n = 8)) +
    scale_x_datetime(date_labels = "%H:%M", date_breaks = "3 hours") +
    scale_color_manual(values = warna_garis) +
    labs(
      title = paste("Perbandingan Kecepatan Angin Rata-rata dan Maksimum"),
      subtitle = paste("Stasiun:", toupper(nama_stasiun), "| Tanggal:", tanggal_teks),
      x = "Waktu (WIB)",
      y = "Kecepatan Angin (m/s)",
      color = "Parameter Angin:"
    ) +
    theme_minimal() +
    theme(
      plot.title = element_text(face = "bold", size = 16, hjust = 0.5, color = "#2C3E50"),
      plot.subtitle = element_text(size = 12, hjust = 0.5, color = "#7F8C8D", margin = margin(b=15)),
      axis.title.x = element_text(face = "bold", margin = margin(t=10)),
      axis.title.y = element_text(face = "bold", margin = margin(r=10)),
      axis.text = element_text(size = 10, color = "black"),
      panel.grid.major.y = element_line(color = "gray80", linetype = "dashed"),
      panel.grid.minor = element_blank(),
      panel.grid.major.x = element_line(color = "gray90"),
      legend.position = "bottom",
      legend.title = element_text(face = "bold", size = 11),
      legend.text = element_text(size = 11),
      legend.background = element_rect(fill = alpha("white", 0.8), color = NA)
    )
  
  nama_stasiun_clean <- str_replace_all(nama_stasiun, " ", "_")
  lokasi_simpan <- file.path(folder_timeseries, paste0("TS_Angin_Clean_", nama_stasiun_clean, "_", folder_tanggal, ".png"))
  
  ggsave(lokasi_simpan, plot = p_line_clean, width = 10, height = 6, dpi = 300)
  total_timeseries <- total_timeseries + 1
}

message("\n=========================================================")
message("PROSES SELESAI TOTAL!")
message("- Grafik Windrose (Perbandingan) tersimpan: ", total_windrose, " file")
message("- Grafik Timeseries (Garis) tersimpan: ", total_timeseries, " file")
message("Lokasi Output:\n1. ", folder_windrose, "\n2. ", folder_timeseries)
message("=========================================================")