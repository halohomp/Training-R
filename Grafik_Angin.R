# ==============================================================================
# SCRIPT VISUALISASI TIMESERIES: KECEPATAN ANGIN RATA-RATA VS MAKSIMUM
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
})

# =====================================================================
# 2. PENGATURAN TANGGAL & DIREKTORI
# =====================================================================
# Atur tanggal yang ingin diplot
tgl_otomatis <- "2026-06-16"
tgl_ref      <- as.Date(tgl_otomatis)

# Mengatur bahasa kalender ke Indonesia
Sys.setlocale("LC_TIME", "Indonesian")
tanggal_teks <- format(tgl_ref, "%d %B %Y")

# Menentukan folder data berdasarkan tanggal (contoh: "16Jun26")
Sys.setlocale("LC_TIME", "English")
folder_tanggal <- format(tgl_ref, "%d%b%y")
Sys.setlocale("LC_TIME", "Indonesian")

folder_path   <- paste0("D:/Cuhar/", folder_tanggal)
folder_simpan <- file.path(folder_path, "Plot_Timeseries")
if (!dir.exists(folder_simpan)) dir.create(folder_simpan, recursive = TRUE)

path_master   <- "D:/Cuhar/Daftar Stasiun.xlsx"

# =====================================================================
# 3. LOAD MASTER STASIUN & PENGUMPULAN DATA
# =====================================================================
message("Membaca Master Stasiun...")
master_stasiun <- suppressMessages(read_excel(path_master))
if("nama" %in% names(master_stasiun) && !("Stasiun" %in% names(master_stasiun))) {
  master_stasiun <- master_stasiun %>% rename(Stasiun = nama)
}

message("Mengumpulkan data kecepatan angin dari file download...")
all_wind_data <- data.frame()

for (nama_stasiun in master_stasiun$Stasiun) {
  file_path <- file.path(folder_path, paste0(nama_stasiun, ".xlsx"))
  
  # Lewati jika file stasiun tersebut belum di-download/tidak ada
  if(file.exists(file_path)) {
    tmp <- tryCatch({
      df <- suppressMessages(read_excel(file_path))
      names(df) <- tolower(names(df)) # Standarisasi nama kolom
      
      # Pastikan kolom yang dibutuhkan tersedia
      if ("tanggal" %in% names(df) && "ws_avg" %in% names(df) && "ws_max" %in% names(df)) {
        data.frame(
          Stasiun = nama_stasiun,
          Tanggal = as.character(df$tanggal),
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
# 4. PRA-PEMROSESAN & RESTRUKTURISASI DATA (PIVOT)
# =====================================================================
data_timeseries <- all_wind_data %>%
  filter(!is.na(ws_avg) & !is.na(ws_max)) %>%
  mutate(
    Tanggal_Clean = str_remove(Tanggal, "\\+00"),
    Waktu_UTC = ymd_hms(Tanggal_Clean, tz = "UTC"),
    Waktu_WIB = with_tz(Waktu_UTC, tzone = "Asia/Jakarta"),
    Tanggal_WIB = as.Date(Waktu_WIB)
  ) %>%
  filter(Tanggal_WIB == tgl_ref) %>% # Filter khusus tanggal target
  
  # Menggabungkan ws_avg dan ws_max ke dalam satu kolom untuk ggplot
  pivot_longer(cols = c(ws_avg, ws_max), names_to = "Parameter", values_to = "Kecepatan") %>%
  mutate(
    Parameter = factor(
      recode(Parameter, "ws_avg" = "Rata-rata (ws_avg)", "ws_max" = "Maksimum (ws_max)"),
      levels = c("Maksimum (ws_max)", "Rata-rata (ws_avg)")
    )
  )

# =====================================================================
# 5. LOOPING PEMBUATAN GRAFIK PER STASIUN
# =====================================================================
warna_garis <- c("Maksimum (ws_max)" = "#E74C3C", "Rata-rata (ws_avg)" = "#2980B9")
stasiun_tersedia <- unique(data_timeseries$Stasiun)
total_sukses <- 0

for (nama_stasiun in stasiun_tersedia) {
  
  # Filter data khusus stasiun ini
  data_plot <- data_timeseries %>% filter(Stasiun == nama_stasiun)
  
  if(nrow(data_plot) == 0) next
  
  message(">> Membuat grafik deret waktu untuk stasiun: ", nama_stasiun)
  
  # Membuat objek plot
  p_line_clean <- ggplot(data_plot, aes(x = Waktu_WIB, y = Kecepatan, color = Parameter, group = Parameter)) +
    
    # Area bayangan (gap antara avg dan max)
    geom_ribbon(data = data_plot %>% pivot_wider(names_from = Parameter, values_from = Kecepatan),
                aes(x = Waktu_WIB, ymin = `Rata-rata (ws_avg)`, ymax = `Maksimum (ws_max)`),
                inherit.aes = FALSE, fill = "gray80", alpha = 0.3) +
    
    # Garis kecepatan angin
    geom_line(linewidth = 1.0) +
    
    # Kustomisasi skala Y dan X
    scale_y_continuous(limits = c(0, max(data_plot$Kecepatan, na.rm = TRUE) + 2), 
                       breaks = pretty_breaks(n = 8)) +
    scale_x_datetime(date_labels = "%H:%M", date_breaks = "3 hours") +
    scale_color_manual(values = warna_garis) +
    
    # Label dan Judul
    labs(
      title = paste("Perbandingan Kecepatan Angin Rata-rata dan Maksimum"),
      subtitle = paste("Stasiun:", toupper(nama_stasiun), "| Tanggal:", tanggal_teks),
      x = "Waktu (WIB)",
      y = "Kecepatan Angin (m/s)",
      color = "Parameter Angin:"
    ) +
    
    # Kustomisasi Tema 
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
  
  # Menyimpan grafik
  nama_stasiun_clean <- str_replace_all(nama_stasiun, " ", "_")
  lokasi_simpan <- file.path(folder_simpan, paste0("TS_Angin_Clean_", nama_stasiun_clean, "_", folder_tanggal, ".png"))
  
  ggsave(lokasi_simpan, plot = p_line_clean, width = 10, height = 6, dpi = 300)
  total_sukses <- total_sukses + 1
}

message("=========================================================")
message("BERHASIL! Total ", total_sukses, " grafik deret waktu angin telah diekspor.")
message("Lokasi: ", folder_simpan)
message("=========================================================")