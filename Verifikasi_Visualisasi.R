# ==============================================================================
# SCRIPT OTOMATISASI TERPADU: DOWNLOAD, REKAP, DAN VISUALISASI CURAH HUJAN BMKG
# ==============================================================================

# --- 1. LOAD SEMUA LIBRARIES ---
suppressPackageStartupMessages({
  library(httr)
  library(rvest)
  library(magick)
  library(readxl)   
  library(sf)
  library(writexl)  
  library(tidyverse)
  library(lubridate)
  library(scales)
  library(tools)
  library(gridExtra) 
})

# --- 2. IDENTITAS PENYAMARAN BROWSER ---
identitas_browser <- add_headers(
  `User-Agent` = "Mozilla/5.0 (Windows NT 10.0; Win64; x64) AppleWebKit/537.36 (KHTML, like Gecko) Chrome/124.0.0.0 Safari/537.36",
  `Referer` = "https://awscenter.bmkg.go.id/",
  `Accept` = "application/vnd.openxmlformats-officedocument.spreadsheetml.sheet, text/html, */*"
)

# ==========================================
# TAHAP 1: PROSES LOGIN & LEWATI CAPTCHA
# ==========================================
url_base <- "https://awscenter.bmkg.go.id/base"
url_login <- "https://awscenter.bmkg.go.id/base/verify"
url_captcha <- "https://awscenter.bmkg.go.id/public/assets/img/captcha.png"

print("Memulai sesi koneksi ke web AWSCenter BMKG...")
session <- handle(url_base)
GET(url_base, handle = session, identitas_browser) 

captcha_img <- GET(url_captcha, handle = session, identitas_browser)
img <- image_read(content(captcha_img, "raw"))
print(img) 

# ---> STOP SEMENTARA DI SINI: Masukkan Captcha <---
jawaban_captcha <- "7" # GANTI ANGKA INI DENGAN HASIL DARI VIEWER!

payload <- list(
  username = "balai1",              
  password = "balai1@2020", 
  captcha = jawaban_captcha          
)

login_attempt <- POST(url_login, body = payload, encode = "form", handle = session, identitas_browser)

if (status_code(login_attempt) != 200) {
  stop("Login gagal! Pastikan password dan Captcha benar. Skrip dihentikan.")
}

print("Login sukses! Memulai proses unduh dan ekstraksi data...")

# ==========================================
# TAHAP 2: PERSIAPAN TABEL, TANGGAL & FOLDER
# ==========================================
daftar_stasiun <- data.frame(
  tipe = c("arg", "aaws", "aws", "aaws", "arg", "arg", "arg", "arg", "arg", "aws", "arg", "arg", "arg", "aws", "arg", "arg", "aws", "arg", "arg", "arg", "aaws", "arg", "aws", "arg", "aaws", "aws", "aws", "aws", "aws", "aws", "manual", "manual", "manual", "manual", "manual", "manual", "manual", "manual"),
  id = c("150260", "STA3212", "STA2068", "STS1001", "150106", "150109", "STA0259", "150262", "150259", "160044", "STA0178", "150108", "150110", "STA2295", "150107", "14032795", "160051", "150111", "150115", "150113", "STA3209", "STA0203", "STW1052", "STG1014", "STA3032", "STA5051", "STA5001", "STW1002", "STA2238", "STW1072", "3000000041", "3000000043", "3000000045", "3000000048", "96037", "96041", "96073", "96075"),
  nama = c("Sunggal", "Hinai", "Staklim_Deliserdang", "Sei_Rejo", "Sinabung", "Salak", "Bahorok", "Merek", "Raya", "Parapat", "Balige", "Harian", "Pakkat", "Dolok Sanggul", "Sipoholon", "Lubuk Barumun", "Sosa", "Arse", "Kualuh Selatan", "Mompang", "Batubara", "Kota Pinang", "Bah Jambi", "Teluk Dalam", "Deli Serdang", "Aek Godang", "Kualanamu", "Belawan", "Tigaras", "Silangit", "Ambarita", "Muara", "Maritim_Balige", "Ajibata", "Geofisika_Deliserdang", "Balai", "Sibolga", "Binaka"),
  stringsAsFactors = FALSE
)

# Masukkan tanggal Anda di sini
tgl_otomatis <- "2026-06-16" 
tgl_awal <- tgl_otomatis    
tgl_akhir <- tgl_otomatis

nama_folder <- format(as.Date(tgl_otomatis), "%d%b%y")
folder_simpan <- paste0("D:/Cuhar/", nama_folder, "/")
folder_plot <- paste0(folder_simpan, "Plot/") 

if (!dir.exists(folder_simpan)) dir.create(folder_simpan, recursive = TRUE)
if (!dir.exists(folder_plot)) dir.create(folder_plot, recursive = TRUE)

daftar_stasiun$RR_Maks_Harian <- NA 

# ==========================================
# TAHAP 3: PROSES UNDUH & FILTER MAKSIMUM
# ==========================================
for(i in 1:nrow(daftar_stasiun)) {
  
  tipe_alat    <- daftar_stasiun$tipe[i]
  id_stasiun   <- daftar_stasiun$id[i]
  nama_stasiun <- daftar_stasiun$nama[i]
  
  # --- LOGIKA SKIP STASIUN MANUAL ---
  if (tipe_alat == "manual") {
    print(sprintf("[%02d/%02d] Stasiun Manual %s terdeteksi. Skip download.", i, nrow(daftar_stasiun), nama_stasiun))
    daftar_stasiun$RR_Maks_Harian[i] <- NA 
    next 
  }
  
  url_download <- paste0("https://apiaws.bmkg.go.id/rawdata/downloadaccesdata/", tipe_alat, "/", id_stasiun, "/", tgl_awal, "/", tgl_akhir)
  nama_file_excel <- paste0(folder_simpan, nama_stasiun, ".xlsx") 
  
  print(sprintf("[%02d/%02d] Memproses %s ...", i, nrow(daftar_stasiun), nama_stasiun))
  
  unduhan <- GET(url_download, 
                 handle = session, 
                 identitas_browser, 
                 write_disk(nama_file_excel, overwrite = TRUE), 
                 config(http_version = 0))
  
  if(status_code(unduhan) == 200){
    tryCatch({
      raw_data <- read_excel(nama_file_excel)
      names(raw_data) <- tolower(names(raw_data))
      
      if ("tanggal" %in% names(raw_data)) {
        waktu_aktual <- as.POSIXct(raw_data$tanggal, tz = "UTC")
        jam_aktual <- format(waktu_aktual, "%H")
        tanggal_aktual <- format(waktu_aktual, "%Y-%m-%d")
        
        filter_kondisi <- (tanggal_aktual == tgl_otomatis) & (jam_aktual != "00")
        raw_data <- raw_data[which(filter_kondisi), ]
      }
      
      if ("rr" %in% names(raw_data)) {
        kolom_rr <- as.numeric(raw_data$rr) 
        
        if(length(kolom_rr) == 0 || all(is.na(kolom_rr))) {
          daftar_stasiun$RR_Maks_Harian[i] <- 0
        } else {
          rr_maks <- max(kolom_rr, na.rm = TRUE)
          daftar_stasiun$RR_Maks_Harian[i] <- ifelse(is.infinite(rr_maks), 0, rr_maks)
        }
      } else {
        daftar_stasiun$RR_Maks_Harian[i] <- 0
      }
      
      print(sprintf("        -> Berhasil! RR Maks: %.1f mm", daftar_stasiun$RR_Maks_Harian[i]))
      
    }, error = function(e){
      print(paste("        -> Error R:", e$message))
    })
  } else { 
    print("        -> GAGAL diunduh dari server AWS.")
  }
  
  Sys.sleep(2) 
} 

# SIMPAN REKAPITULASI
nama_file_rekap <- paste0(folder_simpan, "REKAP_Curah_Hujan_", tgl_otomatis, ".xlsx")
write_xlsx(daftar_stasiun, nama_file_rekap)

print("=========================================================")
print("DOWNLOAD & REKAP SELESAI! Lanjut ke Visualisasi...")
print("=========================================================")

# ==============================================================================
# TAHAP 4: PERSIAPAN VISUALISASI CURAH HUJAN
# ==============================================================================

# 1. SETUP WAKTU DAN ZOOM GRAFIK
tgl_besok <- as.Date(tgl_otomatis) + 1
start_time <- ymd_hms(paste0(tgl_otomatis, " 00:01:00"), tz = "UTC")
end_time   <- ymd_hms(paste0(tgl_besok, " 00:00:00"), tz = "UTC")
zoom_start <- ymd_hms(paste0(tgl_otomatis, " 07:00:00"), tz = "Asia/Jakarta")
zoom_end   <- ymd_hms(paste0(tgl_besok, " 07:00:00"), tz = "Asia/Jakarta") 

# 2. MEMBACA OTOMATIS FILE TEKS PERINGATAN (TERMASUK UPDATE 3)
file_teks1 <- paste0(folder_simpan, "peringatan.txt")
if (file.exists(file_teks1)) { teks_peringatan1 <- paste(readLines(file_teks1, warn = FALSE), collapse = " ")
} else { teks_peringatan1 <- ""; cat("Warning: peringatan.txt tidak ditemukan.\n") }

file_teks2 <- paste0(folder_simpan, "update.txt")
if (file.exists(file_teks2)) { teks_peringatan2 <- paste(readLines(file_teks2, warn = FALSE), collapse = " ")
} else { teks_peringatan2 <- ""; cat("Warning: update.txt tidak ditemukan.\n") }

file_teks3 <- paste0(folder_simpan, "update2.txt")
if (file.exists(file_teks3)) { teks_peringatan3 <- paste(readLines(file_teks3, warn = FALSE), collapse = " ")
} else { teks_peringatan3 <- ""; cat("Warning: update2.txt tidak ditemukan.\n") }

file_teks4 <- paste0(folder_simpan, "update3.txt")
if (file.exists(file_teks4)) { teks_peringatan4 <- paste(readLines(file_teks4, warn = FALSE), collapse = " ")
} else { teks_peringatan4 <- ""; cat("Warning: update3.txt tidak ditemukan.\n") }

# 3. FUNGSI EKSTRAKSI WAKTU OTOMATIS DARI TEKS
ekstrak_waktu_peringatan <- function(teks, label_prefix) {
  if (teks == "") return(NULL)
  pola_regex <- "pkl\\.?\\s*([0-9]{2}:[0-9]{2})"
  waktu_terekstrak <- str_match_all(tolower(teks), pola_regex)[[1]][,2]
  if (length(waktu_terekstrak) < 3) return(NULL)
  
  jam_rilis <- waktu_terekstrak[1]; jam_mulai <- waktu_terekstrak[2]; jam_akhir <- waktu_terekstrak[3]
  
  waktu_rilis_dt <- ymd_hms(paste0(tgl_otomatis, " ", jam_rilis, ":00"), tz = "Asia/Jakarta")
  mulai_pred_dt  <- ymd_hms(paste0(tgl_otomatis, " ", jam_mulai, ":00"), tz = "Asia/Jakarta")
  akhir_pred_dt  <- ymd_hms(paste0(tgl_otomatis, " ", jam_akhir, ":00"), tz = "Asia/Jakarta")
  
  if (mulai_pred_dt < waktu_rilis_dt) mulai_pred_dt <- mulai_pred_dt + days(1)
  if (akhir_pred_dt < mulai_pred_dt) akhir_pred_dt <- akhir_pred_dt + days(1)
  
  return(data.frame(waktu_rilis = waktu_rilis_dt, mulai_pred = mulai_pred_dt, akhir_pred = akhir_pred_dt, label_rilis = paste0(label_prefix, "\n", jam_rilis, " WIB"), stringsAsFactors = FALSE))
}

row_peringatan1 <- ekstrak_waktu_peringatan(teks_peringatan1, "Peringatan Dini")
row_peringatan2 <- ekstrak_waktu_peringatan(teks_peringatan2, "Update Ke-1")
row_peringatan3 <- ekstrak_waktu_peringatan(teks_peringatan3, "Update Ke-2")
row_peringatan4 <- ekstrak_waktu_peringatan(teks_peringatan4, "Update Ke-3") 

kamus_kecamatan <- c("Aek Godang"="Batang Onang", "Bah Jambi"="Jawa Maraja Bah Jambi", "Sei_Rejo"="Sei. Rampah", "Batubara"="Air Putih", "Deli Serdang"="Pagar Merbau", "Deliserdang"="Medan Tembung", "Sinabung"="Tiganderket", "Kualanamu"="Beringin", "Parapat"="Girsang Sipangan Bolon", "Silangit"="Siborong-borong", "Tigaras"="Dolok Pardamean")

# 4. FUNGSI PEMBUAT GRAFIK
buat_grafik_stasiun <- function(file_path, nama_stasiun) {
  kata_kunci <- nama_stasiun
  if (nama_stasiun %in% names(kamus_kecamatan)) {
    kata_kunci <- kamus_kecamatan[[nama_stasiun]]
  }
  
  regex_kunci <- paste0("\\b", tolower(kata_kunci), "\\b")
  
  ada_1 <- str_detect(tolower(teks_peringatan1), regex_kunci)
  ada_2 <- str_detect(tolower(teks_peringatan2), regex_kunci)
  ada_3 <- str_detect(tolower(teks_peringatan3), regex_kunci)
  ada_4 <- str_detect(tolower(teks_peringatan4), regex_kunci) 
  
  tabel_plot <- bind_rows(
    if(ada_1 && !is.null(row_peringatan1)) row_peringatan1 else NULL,
    if(ada_2 && !is.null(row_peringatan2)) row_peringatan2 else NULL,
    if(ada_3 && !is.null(row_peringatan3)) row_peringatan3 else NULL,
    if(ada_4 && !is.null(row_peringatan4)) row_peringatan4 else NULL 
  )
  
  if (nrow(tabel_plot) == 0) { 
    tabel_plot <- data.frame(waktu_rilis = as.POSIXct(character()), mulai_pred = as.POSIXct(character()), akhir_pred = as.POSIXct(character()), label_rilis = character())
  }
  
  data <- suppressMessages(read_excel(file_path))
  
  if (!is.POSIXct(data$Tanggal)) { data$Tanggal <- ymd_hms(data$Tanggal, tz = "UTC")
  } else { attr(data$Tanggal, "tzone") <- "UTC" }
  
  data$rr <- as.numeric(data$rr)
  
  data_filtered <- data %>% filter(!is.na(rr)) %>% filter(Tanggal >= start_time & Tanggal <= end_time) %>% arrange(Tanggal)
  
  if(nrow(data_filtered) == 0) {
    data_filtered <- data.frame(Tanggal = seq(start_time, end_time, by = "10 mins"), rr = 0)
  }
  
  data_minute <- data_filtered %>% mutate(rr = replace_na(rr, 0)) %>% mutate(Cumulative_Smooth = cummax(rr))
  
  data_10min <- data_minute %>%
    mutate(Waktu_10Min = ceiling_date(Tanggal, unit = "10 mins")) %>%
    group_by(Waktu_10Min) %>%
    summarise(max_rr_10min = max(Cumulative_Smooth, na.rm = TRUE), .groups = "drop") %>%
    mutate(Curah_Hujan_10Min = max_rr_10min - lag(max_rr_10min, default = 0)) %>%
    mutate(Curah_Hujan_10Min = ifelse(Curah_Hujan_10Min < 0, 0, Curah_Hujan_10Min))
  
  max_col  <- max(data_10min$Curah_Hujan_10Min, na.rm = TRUE)
  max_line <- max(data_minute$Cumulative_Smooth, na.rm = TRUE)
  
  if(max_col == 0 || is.infinite(max_col)) max_col <- 1
  if(max_line == 0 || is.infinite(max_line)) max_line <- 1
  
  batas_kiri   <- ceiling(max_col / 5) * 5     
  batas_kanan  <- ceiling(max_line / 20) * 20  
  scale_factor <- batas_kanan / batas_kiri
  grid_kiri  <- seq(0, batas_kiri, length.out = 6)
  grid_kanan <- seq(0, batas_kanan, length.out = 6)
  
  waktu_terakhir   <- max(data_minute$Tanggal, na.rm = TRUE)
  total_akumulatif <- max(data_minute$Cumulative_Smooth, na.rm = TRUE)
  if(is.infinite(total_akumulatif)) total_akumulatif <- 0
  
  plot_final <- ggplot() +
    geom_rect(data = tabel_plot, aes(xmin = mulai_pred, xmax = akhir_pred, ymin = 0, ymax = Inf), fill = "#FFD700", alpha = 0.15) +
    geom_text(data = tabel_plot, aes(x = mulai_pred + (akhir_pred - mulai_pred)/2, y = Inf, label = "Rentang Potensi"), color = "orange4", size = 2.2, fontface = "italic", vjust = 1.8) +
    geom_segment(data = data_10min, aes(x = with_tz(Waktu_10Min, "Asia/Jakarta"), xend = with_tz(Waktu_10Min, "Asia/Jakarta"), y = 0, yend = Curah_Hujan_10Min, color = "Curah Hujan Per 10 Menit"), linewidth = 0.8, lineend = "round", alpha = 0.9) +
    geom_line(data = data_minute, aes(x = with_tz(Tanggal, "Asia/Jakarta"), y = Cumulative_Smooth / scale_factor, color = "Akumulatif Rainfall"), linewidth = 0.9) +
    geom_vline(data = tabel_plot, aes(xintercept = waktu_rilis), linetype = "dashed", color = "#228B22", linewidth = 0.7) +
    geom_label(data = tabel_plot, aes(x = waktu_rilis, y = Inf, label = label_rilis), fill = "#228B22", color = "white", fontface = "bold", size = 2, vjust = -0.3, alpha = 0.85) +
    geom_point(aes(x = with_tz(waktu_terakhir, "Asia/Jakarta"), y = total_akumulatif / scale_factor), color = "#d62728", size = 1.5) +
    geom_text(aes(x = with_tz(waktu_terakhir, "Asia/Jakarta"), y = total_akumulatif / scale_factor, label = paste0(round(total_akumulatif, 1), " mm")), color = "#d62728", fontface = "bold", size = 2.5, hjust = 1.1, vjust = -1, show.legend = FALSE) +
    scale_y_continuous(name = "CH /10 Menit (mm)", limits = c(0, batas_kiri), breaks = grid_kiri, expand = expansion(mult = c(0, 0.08)), sec.axis = sec_axis(~ . * scale_factor, name = "Akumulasi (mm)", breaks = grid_kanan)) +
    scale_x_datetime(date_breaks = "2 hours", date_labels = "%H:%M", expand = expansion(mult = c(0.02, 0.05)), timezone = "Asia/Jakarta") +
    labs(title = toupper(nama_stasiun), x = "Waktu (WIB)", subtitle = NULL) +
    scale_color_manual(name = "", values = c("Curah Hujan Per 10 Menit" = "#1f77b4", "Akumulatif Rainfall" = "#d62728"), drop = FALSE, guide = guide_legend(override.aes = list(linetype = c("solid", "solid"), shape = c(NA, NA), linewidth = c(1.5, 1.2)))) +
    coord_cartesian(xlim = c(zoom_start, zoom_end), clip = "off") + 
    theme_minimal() +
    theme(
      legend.position = c(0.12, 0.80), 
      legend.direction = "vertical", 
      legend.background = element_rect(fill = alpha("white", 0.85), color = "grey70", linewidth = 0.4), 
      legend.margin = margin(t = 2, r = 5, b = 2, l = 5), 
      legend.text = element_text(size = 7), 
      panel.grid.major = element_line(color = "grey85", linewidth = 0.3), 
      panel.grid.minor = element_blank(), 
      axis.text.x = element_text(size = 7, angle = 0, hjust = 0.5), 
      axis.text.y = element_text(size = 7), 
      axis.title = element_text(size = 8), 
      axis.title.y.left = element_text(color = "#1f77b4", face = "bold"), 
      axis.text.y.left = element_text(color = "#1f77b4"), 
      axis.title.y.right = element_text(color = "#d62728", face = "bold"), 
      axis.text.y.right = element_text(color = "#d62728"), 
      panel.border = element_rect(color = "grey50", fill = NA, linewidth = 0.6), 
      plot.title = element_text(face = "bold", size = 10, hjust = 0, margin = margin(b=16)), 
      plot.margin = margin(t = 15, r = 15, b = 5, l = 5)
    )
  
  return(plot_final)
}

# ==============================================================================
# TAHAP 5: EKSEKUSI PENGUMPULAN GRAFIK & EXPORT PDF (DISEMPURNAKAN)
# ==============================================================================

cat("\nMembaca file rekap dan mengecek status peringatan dini untuk penentuan urutan...\n")
nama_file_rekap <- paste0(folder_simpan, "REKAP_Curah_Hujan_", tgl_otomatis, ".xlsx")
tabel_rekap <- suppressMessages(read_excel(nama_file_rekap))

cek_peringatan <- function(nama_stasiun) {
  kata_kunci <- nama_stasiun
  if (nama_stasiun %in% names(kamus_kecamatan)) {
    kata_kunci <- kamus_kecamatan[[nama_stasiun]]
  }
  regex_kunci <- paste0("\\b", tolower(kata_kunci), "\\b")
  
  ada_1 <- str_detect(tolower(teks_peringatan1), regex_kunci)
  ada_2 <- str_detect(tolower(teks_peringatan2), regex_kunci)
  ada_3 <- str_detect(tolower(teks_peringatan3), regex_kunci)
  ada_4 <- str_detect(tolower(teks_peringatan4), regex_kunci) 
  
  return(ada_1 | ada_2 | ada_3 | ada_4) 
}

# Mengolah tabel rekap untuk menentukan kategori dan urutan
tabel_rekap_urut <- tabel_rekap %>%
  mutate(
    RR_Maks_Harian = replace_na(as.numeric(RR_Maks_Harian), 0),
    Ada_Peringatan = sapply(nama, cek_peringatan),
    Kategori_Urutan = case_when(
      RR_Maks_Harian > 0 ~ 1,                                
      RR_Maks_Harian == 0 & Ada_Peringatan == TRUE ~ 2,      
      TRUE ~ 3                                               
    )
  ) %>%
  arrange(Kategori_Urutan, desc(RR_Maks_Harian))

# --- PELINDUNG 1: HANYA PROSES JIKA FILE EXCEL-NYA BENAR-BENAR ADA & TIDAK RUSAK ---
daftar_file_urut <- paste0(folder_simpan, tabel_rekap_urut$nama, ".xlsx")
daftar_file_valid <- Filter(function(f) file.exists(f) && file.info(f)$size > 100, daftar_file_urut)

list_semua_grafik <- list()

cat("Mulai memproses pembuatan grafik...\n")
for (file_path in daftar_file_valid) {
  nama_stasiun_bersih <- file_path_sans_ext(basename(file_path)) 
  
  # TryCatch agar skrip tidak berhenti jika ada 1 file yang gagal dibaca
  plot_stasiun <- tryCatch({
    buat_grafik_stasiun(file_path = file_path, nama_stasiun = nama_stasiun_bersih)
  }, error = function(e) {
    cat(sprintf("-> Gagal membuat plot %s: %s\n", nama_stasiun_bersih, e$message))
    return(NULL)
  })
  
  if (!is.null(plot_stasiun)) {
    list_semua_grafik[[nama_stasiun_bersih]] <- plot_stasiun
    cat(sprintf("Memproses Plot: %-15s (Berhasil)\n", nama_stasiun_bersih))
  }
}

# --- PELINDUNG 2: HILANGKAN HALAMAN KOSONG DI PDF ---
cat("\nMenyusun tata letak PDF...\n")

# Saring isi list untuk memastikan 100% adalah objek ggplot (tidak ada yang kosong)
list_final <- list_semua_grafik[!sapply(list_semua_grafik, is.null)]
list_final <- Filter(function(x) inherits(x, "ggplot"), list_final)

if(length(list_final) == 0) {
  cat("\nGAGAL: Tidak ada grafik yang terbentuk! Cek data stasiun di folder.\n")
} else {
  nama_pdf <- paste0(folder_plot, "Verifikasi_Peringatan_Dini_", tgl_otomatis, ".pdf")
  
  # Penggunaan top = NULL mencegah terciptanya lembar kosong di halaman pertama
  layout_pdf <- marrangeGrob(
    grobs = list_final, 
    nrow = 4, 
    ncol = 1, 
    top = NULL,
    padding = unit(0, "line") 
  )
  
  pdf(file = nama_pdf, width = 8.27, height = 11.69)
  print(layout_pdf)
  dev.off() 
  
  cat("\n=======================================================\n")
  cat("SELESAI TOTAL! Laporan PDF siap dengan", length(list_final), "grafik.\n")
  cat("Lokasi File:", nama_pdf, "\n")
  cat("=======================================================\n")
}

# ==============================================================================
# TAHAP 6: PEMETAAN SPASIAL AKUMULASI CURAH HUJAN (1, 3, 5 HARI)
# ==============================================================================
cat("\n=======================================================\n")
cat("MEMULAI PROSES VISUALISASI PETA SPASIAL...\n")

library(sf)
library(tidyverse)
library(readxl)


# --- 1. KONFIGURASI PETA ---
tgl_ref <- as.Date(tgl_otomatis) 
path_shp <- "D:/Cuhar/SHP_Master/"
master_stasiun <- read_excel("D:/Cuhar/Daftar Stasiun.xlsx") %>% select(id, nama, latitude, longitude)

# --- 2. FUNGSI AKUMULASI DATA ---
get_accumulated_data <- function(tgl_mulai, tgl_akhir) {
  rentang <- seq(as.Date(tgl_mulai), as.Date(tgl_akhir), by="day")
  
  list_data <- lapply(rentang, function(t) {
    path <- paste0("D:/Cuhar/", format(t, "%d%b%y"), "/REKAP_Curah_Hujan_", t, ".xlsx")
    if(file.exists(path)) suppressMessages(read_excel(path)) else NULL
  })
  
  bind_rows(list_data) %>%
    group_by(id) %>%
    summarise(total = sum(as.numeric(RR_Maks_Harian), na.rm = TRUE), .groups = 'drop') %>%
    left_join(master_stasiun, by = "id") %>%
    filter(!is.na(latitude), !is.na(longitude))
}

# --- 3. PEMBUATAN LABEL TANGGAL DINAMIS ---
lbl_1 <- paste0("RR 1 Hari\n(", format(tgl_ref, "%d-%m-%Y"), ")")
lbl_3 <- paste0("RR 3 Hari\n(", format(tgl_ref - 2, "%d-%m-%Y"), " s.d ", format(tgl_ref, "%d-%m-%Y"), ")")
lbl_5 <- paste0("RR 5 Hari\n(", format(tgl_ref - 4, "%d-%m-%Y"), " s.d ", format(tgl_ref, "%d-%m-%Y"), ")")

# --- 4. PEMROSESAN DATA ---
cat("Menghitung akumulasi harian...\n")
rr1 <- get_accumulated_data(tgl_ref, tgl_ref) %>% mutate(Index = lbl_1)
rr3 <- get_accumulated_data(tgl_ref - 2, tgl_ref) %>% mutate(Index = lbl_3)
rr5 <- get_accumulated_data(tgl_ref - 4, tgl_ref) %>% mutate(Index = lbl_5)

data_combined <- bind_rows(rr1, rr3, rr5) %>%
  mutate(
    kriteria = cut(total, breaks = c(-Inf, 0, 1, 5, 10, 25, 50, 100, Inf),
                   labels = c("No Rain", "0-1", "1-5", "5-10", "10-25", "25-50", "50-100", ">100"),
                   include.lowest = TRUE),
    Index = factor(Index, levels = c(lbl_1, lbl_3, lbl_5))
  )

stasiun_sf <- st_as_sf(data_combined, coords = c("longitude", "latitude"), crs = 4326, remove = FALSE)

# --- 5. VISUALISASI & SIMPAN PETA ---
cat("Membangun peta spasial...\n")
tryCatch({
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
      plot.title = element_text(hjust = 0.5, face = "bold", size = 14, margin = margin(b = 5)), 
      plot.subtitle = element_text(hjust = 0.5, size = 11, margin = margin(b = 15))             
    ) +
    labs(title = "RAINFALL MONITORING - NORTH SUMATRA", subtitle = paste("Analisis Spasial Akumulasi Curah Hujan Otomatis per", format(tgl_ref, "%d %B %Y")))
  
  nama_file_png <- paste0(folder_plot, "Monitoring_Hujan_", tgl_otomatis, ".png")
  ggsave(nama_file_png, plot = peta_final, width = 13, height = 8.5, dpi = 300)
  
  cat("Peta spasial berhasil disimpan di:\n", nama_file_png, "\n")
  cat("=======================================================\n")
}, error = function(e) {
  cat("Gagal membangun peta. Pastikan file Shapefile (.shp) ada di D:/Cuhar/SHP_Master/\n")
  cat("Pesan Error:", e$message, "\n")
})