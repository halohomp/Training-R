# =====================================================================
# SCRIPT VISUALISASI SUHU UDARA: 3 HARI (10 MENIT) - SORTING SUHU
# (VERSI OTOMATIS BERDASARKAN MASTER STASIUN & HASIL DOWNLOAD)
# =====================================================================

# 1. Load Library
suppressPackageStartupMessages({
  library(readxl)   
  library(dplyr)     
  library(ggplot2)   
  library(lubridate) 
  library(stringr)
})

# =====================================================================
# 2. PENGATURAN TANGGAL & PATH FILE
# =====================================================================
tgl_terakhir <- as.Date("2026-06-16") 
tgl_vektor   <- seq(tgl_terakhir - 2, tgl_terakhir, by = "days")

# Kunci bahasa kalender ke "English" SEMENTARA agar format %b konsisten (May, Jun, dsb.)
Sys.setlocale("LC_TIME", "English") 
folder_sumber <- paste0("D:/Cuhar/", format(tgl_vektor, "%d%b%y"))
folder_simpan <- paste0("D:/Cuhar/", format(tgl_terakhir, "%d%b%y"), "/Plot")
dir.create(folder_simpan, recursive = TRUE, showWarnings = FALSE)
Sys.setlocale("LC_TIME", "Indonesian") # Kembalikan ke Bahasa Indonesia

path_master <- "D:/Cuhar/Daftar Stasiun.xlsx"

# =====================================================================
# 3. LOAD DATA MASTER STASIUN & KOORDINAT
# =====================================================================
message("Membaca Master Stasiun...")
master_stasiun <- suppressMessages(read_excel(path_master))
if("nama" %in% names(master_stasiun) && !("Stasiun" %in% names(master_stasiun))) {
  master_stasiun <- master_stasiun %>% rename(Stasiun = nama)
}
master_stasiun <- master_stasiun %>%
  mutate(
    latitude  = as.numeric(str_replace_all(as.character(latitude), ",", ".")),
    longitude = as.numeric(str_replace_all(as.character(longitude), ",", "."))
  )

# =====================================================================
# 4. MEMBACA SELURUH DATA DOWNLOAD BERDASARKAN MASTER STASIUN
# =====================================================================
message("Mengumpulkan data suhu udara lintas hari dari file download...")
all_temp_data <- data.frame()

for (dir in folder_sumber) {
  if(!dir.exists(dir)) next
  
  # Looping membaca file berdasarkan nama di Daftar Stasiun
  for (stasiun_nama in master_stasiun$Stasiun) {
    file_path <- file.path(dir, paste0(stasiun_nama, ".xlsx"))
    
    if(file.exists(file_path)) {
      tmp <- tryCatch({
        df <- suppressMessages(read_excel(file_path))
        names(df) <- tolower(names(df)) # Standarisasi nama kolom ke huruf kecil
        
        if ("tanggal" %in% names(df) && "tt_air_avg" %in% names(df)) {
          data.frame(
            Stasiun = stasiun_nama,
            Tanggal = as.character(df$tanggal),
            tt_air_avg = as.numeric(df$tt_air_avg),
            stringsAsFactors = FALSE
          )
        } else { NULL }
      }, error = function(e) NULL)
      
      if (!is.null(tmp)) all_temp_data <- bind_rows(all_temp_data, tmp)
    }
  }
}

if(nrow(all_temp_data) == 0) stop("GAGAL: Tidak ada data valid yang berhasil dibaca.")

# =====================================================================
# 5. PRA-PEMROSESAN & PENGURUTAN SUHU (DARI TERPANAS KE TERDINGIN)
# =====================================================================
data_suhu_kontinyu <- all_temp_data %>%
  filter(!is.na(tt_air_avg)) %>%
  mutate(
    Tanggal_Clean = str_remove(Tanggal, "\\+00"),
    Waktu_UTC = ymd_hms(Tanggal_Clean, tz = "UTC"),
    Waktu_WIB = with_tz(Waktu_UTC, tzone = "Asia/Jakarta"),
    Waktu_10m = round_date(Waktu_WIB, "10 mins")
  ) %>%
  group_by(Stasiun, Waktu_10m) %>%
  summarise(Suhu_Rata = mean(tt_air_avg, na.rm = TRUE), .groups = 'drop')

# Mengurutkan stasiun berdasarkan suhu keseluruhan rata-rata
urutan_suhu <- data_suhu_kontinyu %>%
  group_by(Stasiun) %>%
  summarise(Suhu_Keseluruhan = mean(Suhu_Rata, na.rm = TRUE)) %>%
  arrange(desc(Suhu_Keseluruhan)) %>%
  pull(Stasiun)

data_suhu_kontinyu <- data_suhu_kontinyu %>%
  mutate(Stasiun = factor(Stasiun, levels = urutan_suhu))

target_stasiun_urut <- as.character(urutan_suhu)
message(">> Info: Urutan stasiun terpanas: ", paste(target_stasiun_urut, collapse = ", "))

# =====================================================================
# 6. PENGATURAN BATAS WAKTU METEOROLOGI (DINAMIS LINTAS BULAN)
# =====================================================================
waktu_mulai   <- ymd_hms(paste0(tgl_vektor[1], " 07:00:00"), tz = "Asia/Jakarta")
waktu_selesai <- ymd_hms(paste0(tgl_terakhir + 1, " 07:00:00"), tz = "Asia/Jakarta")

garis_hari_meteorologi <- seq(waktu_mulai, waktu_selesai, by = "24 hours")
teks_periode <- paste(format(tgl_vektor[1], "%d %B"), "-", format(tgl_terakhir, "%d %B %Y"))

# Fungsi cerdas untuk label waktu di sumbu X
label_waktu_tengah <- function(waktu_vektor) {
  hasil <- character(length(waktu_vektor))
  for (i in seq_along(waktu_vektor)) {
    if (is.na(waktu_vektor[i])) {
      hasil[i] <- ""
    } else {
      jam_teks <- format(waktu_vektor[i], "%H:00")
      if (hour(waktu_vektor[i]) == 19) {
        bulan_indo <- c("Jan", "Feb", "Mar", "Apr", "Mei", "Jun", "Jul", "Ags", "Sep", "Okt", "Nov", "Des")
        tgl_teks <- paste0(format(waktu_vektor[i], "%d"), " ", bulan_indo[month(waktu_vektor[i])], " ", format(waktu_vektor[i], "%Y"))
        hasil[i] <- paste0(jam_teks, "\n", tgl_teks) 
      } else {
        hasil[i] <- jam_teks 
      }
    }
  }
  return(hasil)
}

# =====================================================================
# 7. PEMBUATAN PDF MULTI-HALAMAN DENGAN DUMMY PADDING
# =====================================================================
lokasi_pdf <- file.path(folder_simpan, "Grafik_Suhu_3Hari_PerStasiun.pdf")
pdf(file = lokasi_pdf, width = 11.69, height = 8.27)

# Pecah stasiun menjadi blok 4 stasiun per halaman
stasiun_chunks <- split(target_stasiun_urut, ceiling(seq_along(target_stasiun_urut) / 4))

for (i in seq_along(stasiun_chunks)) {
  
  stasiun_di_halaman_ini <- stasiun_chunks[[i]]
  data_subset <- data_suhu_kontinyu %>% filter(Stasiun %in% stasiun_di_halaman_ini)
  
  if (nrow(data_subset) == 0) next 
  
  # --- KUNCI PERBAIKAN: Padding stasiun "Dummy" agar tinggi grafik selalu sama ---
  if (length(stasiun_di_halaman_ini) < 4) {
    jumlah_kurang <- 4 - length(stasiun_di_halaman_ini)
    # Menggunakan spasi kosong agar label judulnya tidak terlihat
    nama_dummy <- c(" ", "  ", "   ")[1:jumlah_kurang] 
    
    dummy_df <- data.frame(
      Stasiun = rep(nama_dummy, each = 2), # Minimal 2 baris agar geom_line aman
      Waktu_10m = rep(c(waktu_mulai, waktu_selesai), times = jumlah_kurang),
      Suhu_Rata = NA_real_
    )
    
    data_subset <- bind_rows(data_subset, dummy_df)
    stasiun_di_halaman_ini <- c(stasiun_di_halaman_ini, nama_dummy)
  }
  
  # Pastikan urutan faktor terkunci agar stasiun kosong berada di bawah
  data_subset$Stasiun <- factor(data_subset$Stasiun, levels = stasiun_di_halaman_ini)
  
  plot_halaman <- ggplot(data_subset, aes(x = Waktu_10m, y = Suhu_Rata, color = Stasiun)) +
    
    # Garis vertikal pembatas hari meteorologi (07:00 WIB)
    geom_vline(xintercept = garis_hari_meteorologi, linetype = "dashed", color = "gray40", linewidth = 0.7) +
    
    geom_line(linewidth = 0.6, alpha = 0.9) +
    geom_point(size = 0.3, alpha = 0.7) +
    
    facet_wrap(~ Stasiun, ncol = 1, scales = "free_y", drop = FALSE) +
    scale_color_brewer(palette = "Set1") +
    
    scale_x_datetime(
      breaks = seq(waktu_mulai, waktu_selesai, by = "3 hours"), 
      date_minor_breaks = "1 hour",
      labels = label_waktu_tengah,                                
      expand = c(0.01, 0)
    ) +
    
    scale_y_continuous(breaks = seq(10, 40, by = 2), minor_breaks = seq(10, 40, by = 1)) +
    
    labs(
      title = "Suhu Udara Berdasarkan Stasiun ARG, AWS dan AAWS SUMUT (Resolusi 10 Menit)",
      subtitle = paste("Halaman", i, "| Periode:", teks_periode, "| Garis Vertikal: 07:00 WIB | Diurutkan dari Terpanas ke Terdingin"),
      x = "Waktu Pengamatan (WIB)",
      y = "Suhu Udara (°C)"
    ) +
    
    theme_bw() +
    theme(
      plot.title = element_text(face = "bold", size = 14, hjust = 0.5),
      plot.subtitle = element_text(size = 11, hjust = 0.5, color = "#2C3E50", margin = margin(b = 10)),
      
      axis.text.x = element_text(angle = 0, hjust = 0.5, size = 9, color = "black"),
      axis.text.y = element_text(size = 9, color = "black"),
      axis.title.x = element_text(face = "bold", size = 10, margin = margin(t = 8)),
      axis.title.y = element_text(face = "bold", size = 10, margin = margin(r = 8)),
      
      strip.background = element_rect(fill = "#34495E"),
      strip.text = element_text(color = "white", face = "bold", size = 11, margin = margin(t = 5, b = 5)),
      
      panel.grid.major.y = element_line(color = "gray80", linewidth = 0.4),
      panel.grid.major.x = element_line(color = "gray80", linewidth = 0.4),
      panel.grid.minor.y = element_line(color = "gray92", linewidth = 0.2),
      panel.grid.minor.x = element_line(color = "gray92", linewidth = 0.2),
      
      legend.position = "none"
    )
  
  print(plot_halaman)
}

invisible(dev.off())

message("=========================================================")
message("BERHASIL! Stasiun diurutkan otomatis, PDF tersimpan di:\n", lokasi_pdf)