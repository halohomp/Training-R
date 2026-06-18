# =====================================================================
# SCRIPT OTOMATISASI WINDROSE DIURNAL (8 MATA ANGIN) 
# Sumber Data: Hasil Download AWS/ARG & Master Stasiun
# =====================================================================

# 1. Load library
suppressPackageStartupMessages({
  library(readxl)   
  library(dplyr)     
  library(ggplot2)   
  library(lubridate) 
  library(RColorBrewer) 
  library(patchwork) 
  library(stringr)   
})

# =====================================================================
# 2. PENGATURAN PARAMETER GLOBAL & PATH
# =====================================================================
# Atur tanggal yang ingin diplot
tgl_otomatis <- "2026-06-16"
tgl_ref      <- as.Date(tgl_otomatis)
tanggal_teks <- format(tgl_ref, "%d %B %Y")

# Kunci bahasa kalender ke "English" SEMENTARA agar format %b konsisten
Sys.setlocale("LC_TIME", "English") 
folder_tanggal <- format(tgl_ref, "%d%b%y")
Sys.setlocale("LC_TIME", "Indonesian")

folder_path  <- paste0("D:/Cuhar/", folder_tanggal)
folder_plot  <- file.path(folder_path, "Plot")
if (!dir.exists(folder_plot)) dir.create(folder_plot, recursive = TRUE)

path_master  <- "D:/Cuhar/Daftar Stasiun.xlsx"

# =====================================================================
# 3. LOAD MASTER STASIUN & PENGATURAN LEVEL ANGIN
# =====================================================================
message("Membaca Master Stasiun...")
master_stasiun <- suppressMessages(read_excel(path_master))
if("nama" %in% names(master_stasiun) && !("Stasiun" %in% names(master_stasiun))) {
  master_stasiun <- master_stasiun %>% rename(Stasiun = nama)
}

urutan_blok <- c("07:00 - 10:00", "10:00 - 13:00", "13:00 - 16:00", 
                 "16:00 - 19:00", "19:00 - 22:00", "22:00 - 01:00", 
                 "01:00 - 04:00", "04:00 - 07:00")

level_arah <- c("N", "NE", "E", "SE", "S", "SW", "W", "NW")
level_kecepatan <- c("< 2", "2 - 4", "4 - 6", "6 - 8", "8 - 10", 
                     "10 - 12", "12 - 14", "14 - 16", "16 - 18", 
                     "18 - 20", "> 20")

warna_windrose <- colorRampPalette(rev(brewer.pal(11, "Spectral")))(11)
names(warna_windrose) <- level_kecepatan 

# =====================================================================
# 4. FUNGSI PEMBUAT 1 KOTAK WINDROSE
# =====================================================================
buat_windrose_premium <- function(df_blok, nama_blok) {
  
  if(nrow(df_blok) == 0 || all(is.na(df_blok$Persentase) | df_blok$Persentase == 0)) {
    batas_maks_dinamis <- 10
  } else {
    akumulasi_arah <- df_blok %>%
      group_by(Arah_Angin) %>%
      summarise(Total_Persen = sum(Persentase, na.rm = TRUE))
    
    nilai_max_persen <- max(akumulasi_arah$Total_Persen, na.rm = TRUE)
    
    if (nilai_max_persen == 0 || is.na(nilai_max_persen)) {
      batas_maks_dinamis <- 10
    } else {
      batas_maks_dinamis <- (floor(nilai_max_persen / 10) + 1) * 10
    }
  }
  
  ggplot(df_blok, aes(x = Arah_Angin, y = Persentase, fill = Kecepatan_Angin)) +
    geom_bar(stat = "identity", width = 0.95, color = "black", linewidth = 0.15) + 
    coord_polar(theta = "x", start = -pi/8) + 
    scale_fill_manual(values = warna_windrose, drop = FALSE) + 
    scale_y_continuous(limits = c(0, batas_maks_dinamis), breaks = seq(0, batas_maks_dinamis, by = 10)) +
    
    geom_label(data = data.frame(y = seq(10, batas_maks_dinamis, by = 10)), 
               aes(x = 1.5, y = y, label = paste0(y, "%")), 
               inherit.aes = FALSE, size = 2.8, fontface = "bold", color = "black",
               fill = alpha("white", 0.5), linewidth = 0, label.padding = unit(0.1, "lines")) +
    
    facet_wrap(~ Blok_3_Jam) + 
    theme_minimal() +
    labs(x = NULL, y = NULL, fill = "Kecepatan\n(m/s)") +
    theme(
      axis.text.x = element_text(size = 9, face = "bold", color = "black"),
      axis.text.y = element_blank(),
      axis.ticks.y = element_blank(),
      panel.grid.major = element_line(color = "gray70", linetype = "solid", linewidth = 0.35), 
      panel.background = element_rect(fill = "white", color = NA),
      plot.background = element_rect(fill = "white", color = NA),
      strip.text = element_text(size = 11, face = "bold", color = "white"),
      strip.background = element_rect(fill = "#2C3E50", color = NA) 
    )
}

# =====================================================================
# 5. MEMBUKA KONEKSI PDF & LOOP UTAMA BERDASARKAN DAFTAR STASIUN
# =====================================================================
total_sukses <- 0
nama_file_pdf <- file.path(folder_plot, paste0("Kompilasi_Windrose_Diurnal_", tgl_otomatis, ".pdf"))

pdf(file = nama_file_pdf, width = 11.69, height = 8.27)

message("Memulai proses pembuatan grafik windrose...")

for (nama_stasiun in master_stasiun$Stasiun) {
  
  file_path <- file.path(folder_path, paste0(nama_stasiun, ".xlsx"))
  
  # Lewati jika file stasiun tersebut belum di-download/tidak ada
  if(!file.exists(file_path)) next
  
  # Baca data dan amankan jika file rusak (corrupt)
  data_mentah <- tryCatch(suppressMessages(read_excel(file_path)), error = function(e) NULL)
  if (is.null(data_mentah)) next
  
  # Standarisasi nama kolom ke huruf kecil
  names(data_mentah) <- tolower(names(data_mentah))
  
  # Lanjutkan hanya jika kolom yang dibutuhkan tersedia
  if ("tanggal" %in% names(data_mentah) && "wd_avg" %in% names(data_mentah) && "ws_avg" %in% names(data_mentah)) {
    
    message("Memproses stasiun: ", nama_stasiun, " ...")
    
    data_stasiun_ini <- data_mentah %>%
      mutate(
        Tanggal = as.character(tanggal),
        wd_avg = as.numeric(wd_avg),
        ws_avg = as.numeric(ws_avg)
      ) %>%
      filter(!is.na(wd_avg) & !is.na(ws_avg))
    
    if (nrow(data_stasiun_ini) == 0) {
      message(" -> Data angin kosong, dilewati.")
      next
    }
    
    # Pra-pemrosesan waktu & pemfilteran sesuai tanggal target
    data_bersih <- data_stasiun_ini %>%
      mutate(
        Tanggal_Clean = str_remove(Tanggal, "\\+00"),
        Waktu_UTC = ymd_hms(Tanggal_Clean, tz = "UTC"),
        Waktu_WIB = with_tz(Waktu_UTC, tzone = "Asia/Jakarta"),
        Tanggal_WIB = as.Date(Waktu_WIB),
        Jam = hour(Waktu_WIB),
        Blok_Hitung = (((Jam - 7) %% 24) %/% 3) * 3 + 7,
        Blok_Mulai = Blok_Hitung %% 24, 
        Blok_Selesai = (Blok_Mulai + 3) %% 24, 
        Label_Blok = sprintf("%02d:00 - %02d:00", Blok_Mulai, Blok_Selesai),
        Blok_3_Jam = factor(Label_Blok, levels = urutan_blok)
      ) %>%
      filter(Tanggal_WIB == tgl_ref) # Ekstrak khusus tanggal yang diminta
    
    if (nrow(data_bersih) == 0) {
      message(" -> Tidak ada data pada tanggal target, dilewati.")
      next
    }
    
    # Hitung persentase arah dan kecepatan angin
    data_summary_3jam <- data_bersih %>%
      mutate(
        WD_shifted = (wd_avg + 22.5) %% 360,
        Arah_Angin = factor(cut(WD_shifted, breaks = seq(0, 360, by = 45), right = FALSE, labels = level_arah), levels = level_arah),
        Kecepatan_Angin = factor(cut(ws_avg, breaks = c(-Inf, 2, 4, 6, 8, 10, 12, 14, 16, 18, 20, Inf), labels = level_kecepatan), levels = level_kecepatan)
      ) %>%
      count(Blok_3_Jam, Arah_Angin, Kecepatan_Angin, .drop = FALSE) %>%
      group_by(Blok_3_Jam) %>%
      mutate(Persentase = (n / sum(n)) * 100) %>%
      mutate(Persentase = ifelse(is.na(Persentase), 0, Persentase)) %>% 
      ungroup()
    
    # Pecah data menjadi list 8 blok waktu
    list_data <- split(data_summary_3jam, data_summary_3jam$Blok_3_Jam)
    
    # Panggil fungsi plot untuk masing-masing blok waktu
    daftar_plot <- lapply(names(list_data), function(nama) {
      buat_windrose_premium(list_data[[nama]], nama)
    })
    
    # Gabungkan 8 plot menjadi 1 tata letak rapi
    plot_gabungan <- wrap_plots(daftar_plot, ncol = 4) + 
      plot_layout(guides = "collect") + 
      plot_annotation(
        title = paste("Windrose Diurnal Tanggal", tanggal_teks),
        subtitle = paste("Stasiun:", toupper(nama_stasiun)),
        theme = theme(
          plot.title = element_text(face = "bold", hjust = 0.5, size = 18, margin = margin(b = 5)),
          plot.subtitle = element_text(face = "bold", hjust = 0.5, size = 14, color = "#2C3E50", margin = margin(b = 15)),
          plot.background = element_rect(fill = "white", color = NA)
        )
      )
    
    print(plot_gabungan)
    total_sukses <- total_sukses + 1
  }
}

dev.off()

message("\n=========================================================")
message("PROSES SELESAI! Total stasiun berhasil direkam: ", total_sukses)
message("File PDF tersimpan di:\n", nama_file_pdf)
message("=========================================================")