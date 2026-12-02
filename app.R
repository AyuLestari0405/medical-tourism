# ==============================================================================
# MedTour Analytics – Global Medical Tourism Intelligence Dashboard
# Version 3.0 | Premium Bilingual (Bahasa Indonesia / English)
# Sidebar: Maroon/Burgundy (#68113F) | Background: Warm Grey Gradient
# KPI: Crimson (#8B0D37), Orange (#F28C28), Terracotta (#C06436), Teal (#145B66)
# 7 Navigation Pages: Overview, Regression, Concierge, Business, Hospitals,
#                     Tourism, Procedures
# ==============================================================================

# 1. PACKAGES ----------------------------------------------------------------
required_packages <- c("shiny", "plotly", "DT", "jsonlite")
missing_pkgs <- required_packages[!vapply(required_packages, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing_pkgs) > 0 && interactive()) {
  user_lib <- Sys.getenv("R_LIBS_USER")
  if (!dir.exists(user_lib)) try(dir.create(user_lib, recursive = TRUE), silent = TRUE)
  tryCatch(
    install.packages(missing_pkgs, repos = "https://cloud.r-project.org"),
    error = function(e) warning("Gagal memasang paket: ", conditionMessage(e))
  )
}
suppressPackageStartupMessages({
  library(shiny); library(plotly); library(DT); library(jsonlite)
})

# 2. DATA LOADING & CLEANING -------------------------------------------------
data_dir <- "data"

safe_read_csv <- function(file_name) {
  path <- file.path(data_dir, file_name)
  if (!file.exists(path)) return(data.frame())
  df <- tryCatch(
    read.csv(path, stringsAsFactors = FALSE, check.names = FALSE,
             fileEncoding = "UTF-8-BOM", na.strings = c("", "NA", "N/A", "-")),
    error = function(e)
      read.csv(path, stringsAsFactors = FALSE, check.names = FALSE,
               na.strings = c("", "NA", "N/A", "-"))
  )
  names(df) <- trimws(names(df))
  for (col in names(df)) if (is.character(df[[col]])) df[[col]] <- trimws(df[[col]])
  df
}
parse_num <- function(x) suppressWarnings(as.numeric(gsub("[^0-9.-]", "", as.character(x))))

raw_wisatawan <- safe_read_csv("tingkat_wisatawan_medis.csv")
raw_rs        <- safe_read_csv("data_rumah_sakit.csv")
raw_tindakan  <- safe_read_csv("jenis_tindakan_medis.csv")
raw_destinasi <- safe_read_csv("pilihan_destinasi_wisata.csv")
raw_hotel     <- safe_read_csv("hotel_pemulihan.csv")

# Clean wisatawan
df_wisatawan <- raw_wisatawan
if (all(c("negara","tahun","jumlah_wisatawan_medis") %in% names(df_wisatawan))) {
  df_wisatawan$tahun <- as.integer(parse_num(df_wisatawan$tahun))
  df_wisatawan$jumlah_wisatawan_medis <- parse_num(df_wisatawan$jumlah_wisatawan_medis)
  df_wisatawan <- df_wisatawan[!is.na(df_wisatawan$tahun) & !is.na(df_wisatawan$jumlah_wisatawan_medis), ]
  df_wisatawan <- df_wisatawan[order(df_wisatawan$negara, df_wisatawan$tahun), ]
}

# Clean RS
df_rs <- raw_rs
if ("negara" %in% names(df_rs)) {
  if ("nama_rumah_sakit" %in% names(df_rs)) names(df_rs)[names(df_rs)=="nama_rumah_sakit"] <- "nama_rs"
  df_rs$is_jci <- grepl("ya|jci", tolower(as.character(df_rs$akreditasi_jci)))
  df_rs$jci_label_id <- ifelse(df_rs$is_jci, "Akreditasi JCI", "Standar Nasional")
  df_rs$jci_label_en <- ifelse(df_rs$is_jci, "JCI Accredited", "National Standard")
}

# Clean destinasi
df_destinasi <- raw_destinasi
if ("destinasi_wisata" %in% names(df_destinasi)) names(df_destinasi)[names(df_destinasi)=="destinasi_wisata"] <- "nama_destinasi"

# Clean tindakan
df_tindakan <- raw_tindakan
if ("kategori_tindakan" %in% names(df_tindakan)) names(df_tindakan)[names(df_tindakan)=="kategori_tindakan"] <- "bidang"
if ("estimasi_waktu_pemulihan" %in% names(df_tindakan)) names(df_tindakan)[names(df_tindakan)=="estimasi_waktu_pemulihan"] <- "waktu_pemulihan"

# Regression datasets
rs_summary <- aggregate(nama_rs ~ negara, data = df_rs, FUN = length); names(rs_summary)[2] <- "total_rs"
rs_jci     <- aggregate(is_jci ~ negara, data = df_rs, FUN = function(x) sum(as.numeric(x))); names(rs_jci)[2] <- "rs_jci"
dw_summary <- aggregate(nama_destinasi ~ negara, data = df_destinasi, FUN = length); names(dw_summary)[2] <- "total_destinasi"
dw_wellness <- aggregate(kategori ~ negara, data = df_destinasi, FUN = function(x) sum(grepl("wellness|kesehatan|spa", tolower(x)))); names(dw_wellness)[2] <- "destinasi_wellness"

tw_latest <- do.call(rbind, lapply(split(df_wisatawan, df_wisatawan$negara), function(s) s[which.max(s$tahun),]))
names(tw_latest)[names(tw_latest)=="jumlah_wisatawan_medis"] <- "wisatawan_terbaru"
names(tw_latest)[names(tw_latest)=="tahun"]                  <- "tahun_terbaru"
tw_avg <- aggregate(jumlah_wisatawan_medis ~ negara, data = df_wisatawan, FUN = mean); names(tw_avg)[2] <- "rata_rata_wisatawan"

df_reg_country <- Reduce(function(a,b) merge(a,b,by="negara",all=TRUE),
                          list(rs_summary, rs_jci, dw_summary, dw_wellness,
                               tw_latest[,c("negara","wisatawan_terbaru","tahun_terbaru")], tw_avg))
df_reg_country$rasio_jci_persen <- round((df_reg_country$rs_jci / df_reg_country$total_rs) * 100, 1)

df_reg_panel <- Reduce(function(a,b) merge(a,b,by="negara",all.x=TRUE),
                        list(df_wisatawan, rs_summary, rs_jci, dw_summary, dw_wellness))
df_reg_panel$rasio_jci_persen <- round((df_reg_panel$rs_jci / df_reg_panel$total_rs) * 100, 1)

df_reg_trend <- df_wisatawan

# KPI Actual
kpi_total_patients     <- sum(tw_latest$wisatawan_terbaru, na.rm = TRUE)
kpi_total_countries    <- length(unique(df_wisatawan$negara))
kpi_total_hospitals    <- nrow(df_rs)
kpi_total_jci          <- sum(df_rs$is_jci)
kpi_jci_pct            <- round((kpi_total_jci / kpi_total_hospitals) * 100, 1)
kpi_total_destinations <- nrow(df_destinasi)
kpi_total_procedures   <- nrow(df_tindakan)

# 3. GEOGRAPHIC DATA (3D GLOBE) -----------------------------------------------
hub_coords <- data.frame(
  negara = c("China","India","Jepang","Jerman","Korea Selatan","Malaysia",
             "Meksiko","Mesir","Singapura","Swiss","Thailand","Turki"),
  negara_en = c("China","India","Japan","Germany","South Korea","Malaysia",
                "Mexico","Egypt","Singapore","Switzerland","Thailand","Turkey"),
  lat = c(31.2304, 28.6139, 35.6762, 50.1109, 37.5665, 3.1390,
          19.4326, 30.0444, 1.3521, 47.3769, 13.7563, 41.0082),
  lng = c(121.4737, 77.2090, 139.6503, 8.6821, 126.9780, 101.6869,
          -99.1332, 31.2357, 103.8198, 8.5417, 100.5018, 28.9784),
  hub_city = c("Shanghai","New Delhi","Tokyo","Frankfurt","Seoul","Kuala Lumpur",
               "Mexico City","Cairo","Singapore","Zurich","Bangkok","Istanbul"),
  specialty_id = c("Sel Punca & Onkologi","Kardiologi & Ortopedi","Kedokteran Presisi",
                   "Bedah Kompleks & Kanker","Bedah Kosmetik & Kulit","Medical Check-up & Jantung",
                   "Bariatrik & Perawatan Gigi","Oftalmologi & Kebugaran","Onkologi & Transplantasi",
                   "Pemeriksaan Eksekutif & Anti-Aging","Kosmetik, Gigi & Wellness","Transplantasi Rambut & Estetika"),
  specialty_en = c("Stem Cell & Oncology","Cardiology & Orthopedics","Precision Medicine",
                   "Complex Surgery & Oncology","Cosmetic Surgery & Dermatology","Health Screening & Cardiology",
                   "Bariatrics & Dental Care","Ophthalmology & Wellness","Oncology & Transplant",
                   "Executive Check-up & Anti-Aging","Cosmetic, Dental & Wellness","Hair Transplant & Aesthetics"),
  stringsAsFactors = FALSE
)
origin_hub <- list(name="Indonesia", name_en="Indonesia", lat=-6.2088, lng=106.8456, city="Jakarta")

# 4. BILINGUAL DICTIONARY (TERPUSAT) ------------------------------------------
i18n <- list(
  id = list(
    # Brand
    app_title = "MedTour Analytics",
    app_sub   = "Global Medical Tourism Intelligence",
    # Nav
    nav_overview   = "Gambaran Umum",
    nav_regression = "Analisis Regresi",
    nav_concierge  = "Mobilitas Medis & Pendampingan Pasien",
    nav_business   = "Peluang Bisnis",
    nav_hospitals  = "Rumah Sakit",
    nav_tourism    = "Destinasi Wisata",
    nav_procedures = "Tindakan Medis",
    # Header subtitles
    sub_overview   = "Dasbor Intelijen Wisata Medis Global – Data Aktual Terintegrasi",
    sub_regression = "Pemodelan Regresi Parametrik & Diagnostik Statistik Berbasis Data Aktual",
    sub_concierge  = "Layanan Mobilitas Medis Terintegrasi & Pendampingan Pasien International",
    sub_business   = "Analisis Peluang Bisnis & Simulasi Proyeksi Pendapatan Medical Tourism",
    sub_hospitals  = "Direktori Mitra Rumah Sakit International Medical Tourism",
    sub_tourism    = "Direktori Destinasi Wisata Pemulihan & Wellness",
    sub_procedures = "Katalog Tindakan Medis & Estimasi Masa Pemulihan",
    # KPI Cards
    kpi_tourists   = "Total Wisatawan Medis",
    kpi_countries  = "Jumlah Negara",
    kpi_hospitals  = "Jumlah Rumah Sakit",
    kpi_destinations = "Jumlah Destinasi Wisata",
    kpi_procedures = "Jumlah Tindakan Medis",
    # Overview charts
    trend_title    = "Tren Wisatawan Medis (2017–2025)",
    trend_yaxis    = "Jumlah Wisatawan (Ribuan)",
    specialty_dist_title = "Distribusi Tindakan Medis per Bidang",
    network_title  = "Sebaran Rumah Sakit per Negara",
    globe_title    = "Global Medical Network – 3D Globe",
    globe_legend_origin = "Pusat Asal (Indonesia)",
    globe_legend_hub    = "12 Hub Medis",
    globe_legend_route  = "Rute Perjalanan Medis",
    # Globe buttons
    btn_3d = "Globe 3D",
    btn_2d = "Peta 2D",
    # Trend / chart labels
    chart_patients = "Jumlah Pasien",
    chart_country  = "Negara",
    chart_year     = "Tahun",
    # Dispatch tickets
    ticket_title   = "Antrean Dispatch Mobilitas Medis",
    pill_all       = "Semua",
    pill_airport   = "Bandara",
    pill_outpatient = "Rawat Jalan",
    pill_recovery  = "Pemulihan",
    # Referral list
    referral_title = "Rujukan RS Terkini",
    btn_hospitals  = "Lihat Semua RS",
    # Regression
    reg_title      = "PEMODELAN REGRESI PARAMETRIK & DIAGNOSTIK STATISTIK",
    reg_sub        = "Pemodelan ekonometrika berbasis dataset aktual CSV untuk menguji signifikansi pengaruh fasilitas kesehatan dan destinasi terhadap volume wisatawan medis.",
    reg_ds_lbl     = "1. Pilih Dataset:",
    reg_ds_panel   = "Panel Gabungan (Wisatawan × RS & Destinasi, N=44)",
    reg_ds_country = "Agregat Tingkat Negara (Cross-Section, N=12)",
    reg_ds_trend   = "Tren Historis (Time-Series, N=44)",
    reg_model_lbl  = "2. Jenis Model Regresi:",
    reg_simple     = "Regresi Linear Sederhana",
    reg_multiple   = "Regresi Linear Berganda",
    reg_y_lbl      = "3. Variabel Dependen (Y):",
    reg_x_lbl      = "4. Variabel Independen (X):",
    reg_btn        = "Jalankan Analisis Regresi",
    desc_stat_title= "Statistik Deskriptif Variabel Terpilih",
    reg_eq_title   = "Persamaan Regresi Matematis (Estimasi Aktual)",
    reg_sum_title  = "Ringkasan Kebaikan Model",
    reg_coef_title = "Tabel Koefisien & Uji Signifikansi (t-Test)",
    reg_p1_title   = "Plot 1: Scatter Plot & Garis Regresi (95% CI)",
    reg_p2_title   = "Plot 2: Actual vs Predicted",
    reg_p3_title   = "Plot 3: Residual vs Fitted",
    reg_p4_title   = "Plot 4: Normal Q-Q Plot Residual",
    reg_p5_title   = "Plot 5: Coefficient Forest Plot (95% CI)",
    reg_diag_title = "Uji Asumsi Klasik & Diagnostik Model",
    reg_interp_title = "Pembahasan dan Interpretasi Hasil Regresi",
    diag_vif       = "Multikolinearitas (VIF)",
    diag_bp        = "Homoskedastisitas (Breusch-Pagan)",
    diag_sw        = "Normalitas Residual (Shapiro-Wilk)",
    diag_dw        = "Independensi Residual (Durbin-Watson)",
    status_ok      = "Memenuhi Asumsi",
    status_warn    = "Perhatian / Borderline",
    status_fail    = "Tidak Memenuhi Asumsi",
    status_na      = "N/A (1 Prediktor)",
    # Variable labels
    var_jumlah_wisatawan_medis = "Jumlah Wisatawan Medis",
    var_wisatawan_terbaru      = "Wisatawan Medis Terbaru",
    var_rata_rata_wisatawan    = "Rata-Rata Wisatawan",
    var_total_rs               = "Total Rumah Sakit Mitra",
    var_rs_jci                 = "RS Akreditasi JCI",
    var_total_destinasi        = "Total Destinasi Wisata",
    var_destinasi_wellness     = "Destinasi Wellness/Pemulihan",
    var_rasio_jci_persen       = "Rasio Akreditasi JCI (%)",
    var_tahun                  = "Tahun Pengamatan",
    # Coef table headers
    col_variable   = "Variabel",
    col_coef       = "Koefisien (B)",
    col_se         = "Std Error",
    col_t          = "t-Statistik",
    col_p          = "p-Value",
    col_ci_low     = "95% CI Bawah",
    col_ci_high    = "95% CI Atas",
    col_sig        = "Signifikansi",
    # Model summary labels
    lbl_n_obs      = "N Observasi",
    lbl_r2         = "R-Squared",
    lbl_adj_r2     = "Adjusted R²",
    lbl_f_stat     = "F-Statistic",
    lbl_f_pval     = "p-Value Model",
    lbl_rse        = "Residual Std Err",
    # Concierge
    conc_header    = "PROFIL LAYANAN: MOBILITAS MEDIS & PENDAMPINGAN PASIEN",
    conc_sub       = "Konsep layanan mobilitas medis terintegrasi untuk wisatawan medis internasional: dari kedatangan di bandara, pendampingan di rumah sakit, hingga transfer ke destinasi pemulihan.",
    conc_flow_title = "Alur Layanan Pendampingan Pasien",
    conc_s1_title  = "1. Penjemputan Bandara",
    conc_s1_desc   = "Layanan penjemputan langsung dari gerbang kedatangan internasional menggunakan armada WAV (Wheelchair Accessible Vehicle) ke rumah sakit mitra.",
    conc_s2_title  = "2. Transportasi ke Rumah Sakit",
    conc_s2_desc   = "Antar-jemput terjadwal dari penginapan pasien menuju fasilitas rumah sakit mitra untuk prosedur atau rawat inap.",
    conc_s3_title  = "3. Transportasi Janji Medis",
    conc_s3_desc   = "Layanan shuttle terjadwal untuk janji temu medis, kontrol rawat jalan, dan pemeriksaan diagnostik rutin.",
    conc_s4_title  = "4. Transportasi Hotel Pemulihan",
    conc_s4_desc   = "Transfer terproteksi pasca-prosedur menuju hotel pemulihan atau resort wellness yang ramah pasien.",
    conc_s5_title  = "5. Bantuan Administratif",
    conc_s5_desc   = "Pendampingan pengurusan dokumen medis, asuransi, visa medis, dan formulir administrasi rumah sakit.",
    conc_s6_title  = "6. Koordinasi Janji Rumah Sakit",
    conc_s6_desc   = "Penjadwalan dan konfirmasi janji medis dengan spesialis di rumah sakit mitra, termasuk pemberitahuan pengingat.",
    conc_s7_title  = "7. Bantuan Perjalanan Pasien",
    conc_s7_desc   = "Layanan concierge komprehensif: pengurusan tiket, akomodasi, penerjemah medis, dan dukungan perjalanan 24/7.",
    conc_s8_title  = "8. Integrasi Mitra Rumah Sakit",
    conc_s8_desc   = "Sistem integrasi dan komunikasi dengan jaringan rumah sakit mitra internasional untuk koordinasi layanan medis.",
    conc_s9_title  = "9. Integrasi Hotel Pemulihan",
    conc_s9_desc   = "Kerjasama dengan hotel dan resort pemulihan untuk memberikan paket menginap yang sesuai kebutuhan pasien pasca-operasi.",
    conc_note      = "Catatan: Layanan kemitraan masih dalam tahap pengembangan. Daftar mitra aktual akan diumumkan setelah perjanjian kerjasama resmi ditandatangani.",
    conc_fleet_title = "Spesifikasi Armada & Standar Keamanan",
    conc_fleet_1   = "Kendaraan lift hidrolik otomatis (WAV)",
    conc_fleet_2   = "Suspensi udara halus untuk kenyamanan pasca-operasi",
    conc_fleet_3   = "Oksigen portable medis tersertifikasi",
    conc_fleet_4   = "Driver terlatih perawatan pasien & first aid",
    conc_fleet_5   = "GPS realtime & monitoring 24/7",
    conc_fleet_6   = "Sterilisasi kendaraan standar medis",
    # Business
    biz_header     = "PELUANG BISNIS MEDICAL TOURISM",
    biz_sub        = "Analisis peluang bisnis, target pasar, dan proyeksi pendapatan layanan pendampingan wisata medis internasional.",
    biz_concept_title = "Konsep Layanan",
    biz_concept_text  = "MedTour Analytics menyediakan platform layanan pendampingan wisata medis end-to-end untuk pasien internasional yang bepergian ke destinasi medis global. Layanan mencakup koordinasi medis, transportasi, akomodasi pemulihan, dan pendampingan administratif.",
    biz_market_title  = "Target Pasar",
    biz_market_text   = "Pasien internasional dari Indonesia dan Asia Tenggara yang mencari layanan medis berkualitas tinggi dengan biaya lebih terjangkau di negara-negara hub medis (Thailand, Korea Selatan, Malaysia, Singapura, India, Turki, dan lainnya).",
    biz_rs_title   = "Potensi Kerjasama Rumah Sakit",
    biz_rs_text    = "Jaringan 171 rumah sakit internasional (43% akreditasi JCI) di 12 negara hub medis membuka peluang kemitraan resmi untuk program referral pasien dan paket layanan terintegrasi.",
    biz_hotel_title = "Potensi Kerjasama Hotel Pemulihan",
    biz_hotel_text  = "168 destinasi wisata pemulihan dan wellness di 12 negara hub medis dapat dijadikan mitra paket pemulihan pasca-prosedur. Dataset hotel pemulihan sedang dalam proses pengumpulan.",
    biz_transport_title = "Layanan Transportasi Pasien",
    biz_transport_text  = "Armada transportasi khusus pasien dengan standar medis untuk penjemputan bandara, shuttle klinik, dan transfer pemulihan. Model pendapatan berbasis per-layanan dengan margin 30-50%.",
    biz_value_title = "Nilai Tambah Bisnis",
    biz_value_1    = "Platform data intelijen medical tourism yang dapat dipercaya",
    biz_value_2    = "Jaringan mitra rumah sakit JCI-accredited di 12 negara",
    biz_value_3    = "Layanan concierge terintegrasi A-to-Z untuk pasien",
    biz_value_4    = "Model bisnis scalable dengan overhead rendah",
    biz_value_5    = "Dashboard analitik untuk pengambilan keputusan berbasis data",
    # Calculator
    calc_title     = "KALKULATOR PROYEKSI PENDAPATAN",
    calc_sub       = "Simulasi proyeksi pendapatan berdasarkan volume pasien dan tarif layanan. Hasil merupakan estimasi, bukan pendapatan aktual.",
    calc_pat_lbl   = "Estimasi Jumlah Pasien (per Bulan):",
    calc_rate_lbl  = "Tarif Layanan per Pasien (USD):",
    calc_varcost_lbl = "Biaya Operasional per Pasien (USD):",
    calc_fixed_lbl = "Biaya Operasional Tetap Bulanan (USD):",
    calc_rev       = "Total Pendapatan",
    calc_cost      = "Total Biaya Operasional",
    calc_profit    = "Estimasi Laba",
    calc_margin    = "Margin Keuntungan",
    calc_annual    = "Proyeksi Tahunan",
    calc_scen_low  = "Skenario Rendah (Konservatif)",
    calc_scen_med  = "Skenario Sedang (Realistis)",
    calc_scen_high = "Skenario Tinggi (Ekspansi)",
    calc_disclaimer= "*Hasil kalkulator merupakan simulasi proyeksi model bisnis. Bukan laporan keuangan aktual. Gunakan sebagai referensi perencanaan awal.",
    calc_waterfall = "Breakdown Struktur Keuangan Proyeksi",
    calc_scen_title = "Simulasi Tiga Skenario Laba Bersih",
    hotel_unavail  = "Dataset hotel pemulihan belum tersedia. Struktur data telah disiapkan dan dapat diintegrasikan ketika dataset tersedia.",
    # Hospitals
    hosp_filter_country = "Pilih Negara:",
    hosp_filter_jci     = "Akreditasi JCI:",
    hosp_all            = "Semua",
    hosp_jci_yes        = "Akreditasi JCI",
    hosp_jci_no         = "Standar Nasional",
    hosp_col_name       = "Nama Rumah Sakit",
    hosp_col_country    = "Negara",
    hosp_col_state      = "Provinsi/Negara Bagian",
    hosp_col_city       = "Kota",
    hosp_col_accred     = "Akreditasi",
    # Tourism
    tour_filter_cat     = "Pilih Kategori:",
    tour_col_dest       = "Destinasi Wisata",
    tour_col_country    = "Negara",
    tour_col_city       = "Kota",
    tour_col_cat        = "Kategori",
    # Procedures
    proc_filter_spec    = "Pilih Bidang Spesialisasi:",
    proc_col_name       = "Tindakan Medis",
    proc_col_spec       = "Bidang Spesialisasi",
    proc_col_recovery   = "Estimasi Masa Pemulihan",
    # DT language
    dt_search      = "Cari:",
    dt_length      = "Tampilkan _MENU_ entri",
    dt_info        = "Menampilkan _START_ sampai _END_ dari _TOTAL_ data"
  ),
  en = list(
    app_title = "MedTour Analytics",
    app_sub   = "Global Medical Tourism Intelligence",
    nav_overview   = "Overview",
    nav_regression = "Regression Analysis",
    nav_concierge  = "Medical Mobility & Concierge",
    nav_business   = "Business Opportunities",
    nav_hospitals  = "Hospitals",
    nav_tourism    = "Tourism Destinations",
    nav_procedures = "Medical Procedures",
    sub_overview   = "Global Medical Tourism Intelligence Dashboard – Live Integrated Data",
    sub_regression = "Parametric Regression Modeling & Statistical Diagnostics from Actual Datasets",
    sub_concierge  = "Integrated Medical Mobility & International Patient Concierge Services",
    sub_business   = "Business Opportunity Analysis & Medical Tourism Revenue Projection Simulation",
    sub_hospitals  = "International Medical Tourism Partner Hospital Directory",
    sub_tourism    = "Recovery & Wellness Tourism Destination Directory",
    sub_procedures = "Medical Procedures Catalog & Convalescence Timeline",
    kpi_tourists   = "Total Medical Tourists",
    kpi_countries  = "Number of Countries",
    kpi_hospitals  = "Number of Hospitals",
    kpi_destinations = "Tourism Destinations",
    kpi_procedures = "Medical Procedures",
    trend_title    = "Medical Tourist Trends (2017–2025)",
    trend_yaxis    = "Number of Tourists (Thousands)",
    specialty_dist_title = "Medical Procedures by Specialty Field",
    network_title  = "Hospital Distribution by Country",
    globe_title    = "Global Medical Network – 3D Globe",
    globe_legend_origin = "Patient Origin (Indonesia)",
    globe_legend_hub    = "12 Medical Hubs",
    globe_legend_route  = "Medical Travel Routes",
    btn_3d = "3D Globe",
    btn_2d = "2D Map",
    chart_patients = "Patient Count",
    chart_country  = "Country",
    chart_year     = "Year",
    ticket_title   = "Medical Mobility Dispatch Queue",
    pill_all       = "All",
    pill_airport   = "Airport",
    pill_outpatient = "Outpatient",
    pill_recovery  = "Recovery",
    referral_title = "Recent Hospital Referrals",
    btn_hospitals  = "View All Hospitals",
    reg_title      = "PARAMETRIC REGRESSION MODELING & STATISTICAL DIAGNOSTICS",
    reg_sub        = "Empirically-grounded parametric regression based on actual CSV datasets to test significance of healthcare facility and destination drivers on medical tourist volume.",
    reg_ds_lbl     = "1. Select Dataset:",
    reg_ds_panel   = "Combined Panel (Tourists × Hospitals & Destinations, N=44)",
    reg_ds_country = "Country-Level Aggregates (Cross-Section, N=12)",
    reg_ds_trend   = "Historical Time Trend (Time-Series, N=44)",
    reg_model_lbl  = "2. Regression Model Type:",
    reg_simple     = "Simple Linear Regression",
    reg_multiple   = "Multiple Linear Regression",
    reg_y_lbl      = "3. Dependent Variable (Y):",
    reg_x_lbl      = "4. Independent Variable(s) (X):",
    reg_btn        = "Run Regression Analysis",
    desc_stat_title= "Descriptive Statistics of Selected Variables",
    reg_eq_title   = "Estimated Mathematical Regression Equation",
    reg_sum_title  = "Goodness of Fit & Model Summary",
    reg_coef_title = "Regression Coefficients & Significance Tests (t-Test)",
    reg_p1_title   = "Plot 1: Scatter Plot & Regression Line (95% CI)",
    reg_p2_title   = "Plot 2: Actual vs Predicted",
    reg_p3_title   = "Plot 3: Residual vs Fitted",
    reg_p4_title   = "Plot 4: Normal Q-Q Plot of Residuals",
    reg_p5_title   = "Plot 5: Coefficient Forest Plot (95% CI)",
    reg_diag_title = "Classical Assumption Testing & Model Diagnostics",
    reg_interp_title = "Comprehensive Statistical Interpretation & Discussion",
    diag_vif       = "Multicollinearity (VIF)",
    diag_bp        = "Homoscedasticity (Breusch-Pagan)",
    diag_sw        = "Residual Normality (Shapiro-Wilk)",
    diag_dw        = "Error Independence (Durbin-Watson)",
    status_ok      = "Assumption Satisfied",
    status_warn    = "Attention / Borderline",
    status_fail    = "Assumption Violated",
    status_na      = "N/A (1 Predictor)",
    var_jumlah_wisatawan_medis = "Number of Medical Tourists",
    var_wisatawan_terbaru      = "Latest Medical Tourists",
    var_rata_rata_wisatawan    = "Average Tourist Count",
    var_total_rs               = "Total Partner Hospitals",
    var_rs_jci                 = "JCI Accredited Hospitals",
    var_total_destinasi        = "Total Tourism Spots",
    var_destinasi_wellness     = "Wellness/Recovery Spots",
    var_rasio_jci_persen       = "JCI Accreditation Ratio (%)",
    var_tahun                  = "Observation Year",
    col_variable   = "Predictor",
    col_coef       = "Estimate (B)",
    col_se         = "Std Error",
    col_t          = "t-Statistic",
    col_p          = "p-Value",
    col_ci_low     = "Lower 95% CI",
    col_ci_high    = "Upper 95% CI",
    col_sig        = "Significance",
    lbl_n_obs      = "N Observations",
    lbl_r2         = "R-Squared",
    lbl_adj_r2     = "Adjusted R²",
    lbl_f_stat     = "F-Statistic",
    lbl_f_pval     = "Model p-Value",
    lbl_rse        = "Residual Std Err",
    conc_header    = "SERVICE PROFILE: MEDICAL MOBILITY & CONCIERGE",
    conc_sub       = "Integrated medical mobility concept for international medical tourists: from airport arrival, hospital accompaniment, to recovery destination transfer.",
    conc_flow_title = "Patient Concierge Service Journey",
    conc_s1_title  = "1. Airport Pickup",
    conc_s1_desc   = "Direct pickup from international arrival gate using WAV (Wheelchair Accessible Vehicle) fleet to partner hospitals.",
    conc_s2_title  = "2. Transportation to Hospital",
    conc_s2_desc   = "Scheduled transfers from patient accommodation to partner hospital facilities for procedures or admission.",
    conc_s3_title  = "3. Medical Appointment Transportation",
    conc_s3_desc   = "Scheduled shuttle service for medical appointments, outpatient follow-ups, and routine diagnostic examinations.",
    conc_s4_title  = "4. Recovery Hotel Transportation",
    conc_s4_desc   = "Post-procedure protected transfer to recovery hotels or patient-friendly wellness resorts.",
    conc_s5_title  = "5. Administrative Assistance",
    conc_s5_desc   = "Support with medical records, insurance documents, medical visa, and hospital administrative forms.",
    conc_s6_title  = "6. Hospital Appointment Coordination",
    conc_s6_desc   = "Scheduling and confirmation of medical appointments with specialist physicians at partner hospitals.",
    conc_s7_title  = "7. Patient Travel Assistance",
    conc_s7_desc   = "Comprehensive concierge: ticket handling, accommodation, medical interpreter, and 24/7 travel support.",
    conc_s8_title  = "8. Hospital Partner Integration",
    conc_s8_desc   = "Integration and communication system with international partner hospital networks for coordinated medical services.",
    conc_s9_title  = "9. Recovery Hotel Partner Integration",
    conc_s9_desc   = "Collaboration with recovery hotels and wellness resorts to provide post-procedure accommodation packages.",
    conc_note      = "Note: Partnership services are under development. Active partner list will be announced after formal agreements are signed.",
    conc_fleet_title = "Fleet Specifications & Safety Standards",
    conc_fleet_1   = "Automatic hydraulic lift vehicles (WAV)",
    conc_fleet_2   = "Air suspension for post-operative comfort",
    conc_fleet_3   = "Certified portable medical oxygen",
    conc_fleet_4   = "Drivers trained in patient care & first aid",
    conc_fleet_5   = "Real-time GPS & 24/7 monitoring",
    conc_fleet_6   = "Medical-grade vehicle sanitization",
    biz_header     = "MEDICAL TOURISM BUSINESS OPPORTUNITIES",
    biz_sub        = "Business opportunity analysis, target markets, and revenue projection for international medical tourism concierge services.",
    biz_concept_title = "Service Concept",
    biz_concept_text  = "MedTour Analytics provides an end-to-end medical tourism concierge platform for international patients traveling to global medical destinations. Services include medical coordination, transportation, recovery accommodation, and administrative support.",
    biz_market_title  = "Target Market",
    biz_market_text   = "International patients from Indonesia and Southeast Asia seeking high-quality medical services at more affordable costs in medical hub countries (Thailand, South Korea, Malaysia, Singapore, India, Turkey, and others).",
    biz_rs_title   = "Hospital Partnership Potential",
    biz_rs_text    = "Network of 171 international hospitals (43% JCI accredited) across 12 medical hub countries opens opportunities for formal partnership programs for patient referrals and integrated service packages.",
    biz_hotel_title = "Recovery Hotel Partnership Potential",
    biz_hotel_text  = "168 recovery and wellness tourism destinations across 12 medical hub countries can be partnered for post-procedure recovery packages. Recovery hotel dataset is currently being collected.",
    biz_transport_title = "Patient Transportation Services",
    biz_transport_text  = "Medical-grade patient transportation fleet for airport pickup, clinic shuttles, and recovery transfers. Per-service revenue model with 30-50% margins.",
    biz_value_title = "Business Value Proposition",
    biz_value_1    = "Trusted medical tourism intelligence data platform",
    biz_value_2    = "JCI-accredited hospital network across 12 countries",
    biz_value_3    = "Integrated A-to-Z concierge service for patients",
    biz_value_4    = "Scalable business model with low overhead",
    biz_value_5    = "Analytics dashboard for data-driven decision making",
    calc_title     = "REVENUE PROJECTION CALCULATOR",
    calc_sub       = "Revenue projection simulation based on patient volume and service rates. Results are estimates, not actual revenue.",
    calc_pat_lbl   = "Estimated Monthly Patients:",
    calc_rate_lbl  = "Service Rate per Patient (USD):",
    calc_varcost_lbl = "Operating Cost per Patient (USD):",
    calc_fixed_lbl = "Monthly Fixed Operating Costs (USD):",
    calc_rev       = "Total Revenue",
    calc_cost      = "Total Operating Costs",
    calc_profit    = "Estimated Profit",
    calc_margin    = "Profit Margin",
    calc_annual    = "Annual Projection",
    calc_scen_low  = "Low Scenario (Conservative)",
    calc_scen_med  = "Moderate Scenario (Realistic)",
    calc_scen_high = "High Scenario (Aggressive)",
    calc_disclaimer= "*Calculator results are business model projection simulations. Not actual financial reports. Use as initial planning reference.",
    calc_waterfall = "Financial Structure Breakdown",
    calc_scen_title = "Three-Scenario Net Profit Simulation",
    hotel_unavail  = "Recovery hotel dataset not yet available. Data structure has been prepared and can be integrated when dataset is ready.",
    hosp_filter_country = "Select Country:",
    hosp_filter_jci     = "JCI Accreditation:",
    hosp_all            = "All",
    hosp_jci_yes        = "JCI Accredited",
    hosp_jci_no         = "National Standard",
    hosp_col_name       = "Hospital Name",
    hosp_col_country    = "Country",
    hosp_col_state      = "State/Province",
    hosp_col_city       = "City",
    hosp_col_accred     = "Accreditation",
    tour_filter_cat     = "Select Category:",
    tour_col_dest       = "Tourism Destination",
    tour_col_country    = "Country",
    tour_col_city       = "City",
    tour_col_cat        = "Category",
    proc_filter_spec    = "Select Specialty Field:",
    proc_col_name       = "Medical Procedure",
    proc_col_spec       = "Specialty Field",
    proc_col_recovery   = "Convalescence Timeline",
    dt_search      = "Search:",
    dt_length      = "Show _MENU_ entries",
    dt_info        = "Showing _START_ to _END_ of _TOTAL_ entries"
  )
)

# 5. CUSTOM CSS ----------------------------------------------------------------
custom_css <- "
@import url('https://fonts.googleapis.com/css2?family=Plus+Jakarta+Sans:wght@400;500;600;700;800&family=JetBrains+Mono:wght@500;700&display=swap');

:root {
  --sidebar-bg:   #68113F;
  --sidebar-hover:#7d1a4e;
  --sidebar-active:#4e0c2f;
  --accent-orange: #F28C28;
  --accent-terra:  #C06436;
  --accent-teal:   #145B66;
  --kpi-1: #8B0D37;
  --kpi-2: #F28C28;
  --kpi-3: #C06436;
  --kpi-4: #145B66;
  --kpi-5: #68113F;
  --bg-app: linear-gradient(135deg, #f5f0eb 0%, #f8f6f4 40%, #ffffff 100%);
  --card-bg: #ffffff;
  --border: #e8e0d8;
  --text-dark: #1a1118;
  --text-muted: #7a6e78;
  --radius: 14px;
}

* { box-sizing: border-box; margin: 0; padding: 0; }
body, html {
  font-family: 'Plus Jakarta Sans', -apple-system, BlinkMacSystemFont, sans-serif;
  background: var(--bg-app);
  color: var(--text-dark);
  -webkit-font-smoothing: antialiased;
  min-height: 100vh;
}

/* Layout */
.app-wrap { display: flex; min-height: 100vh; }

/* Sidebar */
.medtour-sidebar {
  width: 258px; min-width: 258px;
  background: var(--sidebar-bg);
  color: #fff;
  display: flex; flex-direction: column;
  padding: 20px 14px;
  box-shadow: 3px 0 16px rgba(104,17,63,0.18);
  z-index: 100;
}
.sidebar-brand {
  display: flex; align-items: center; gap: 12px;
  padding: 0 6px 24px 6px;
  border-bottom: 1px solid rgba(255,255,255,0.12);
  margin-bottom: 20px;
}
.brand-icon {
  width: 40px; height: 40px; border-radius: 12px;
  background: rgba(255,255,255,0.15);
  display: flex; align-items: center; justify-content: center;
  font-size: 20px;
}
.brand-text h2 { font-size: 18px; font-weight: 800; letter-spacing: -0.5px; color: #fff; }
.brand-text p  { font-size: 9.5px; color: rgba(255,255,255,0.65); font-weight: 500; letter-spacing: 0.5px; text-transform: uppercase; }

.sidebar-nav { flex-grow: 1; display: flex; flex-direction: column; gap: 4px; }
.nav-btn {
  display: flex; align-items: center; gap: 10px;
  width: 100%; padding: 10px 12px;
  border: none; background: transparent;
  color: rgba(255,255,255,0.78);
  font-size: 12.5px; font-weight: 600;
  border-radius: 10px; cursor: pointer;
  text-align: left; transition: all 0.18s ease;
}
.nav-btn:hover { background: var(--sidebar-hover); color: #fff; }
.nav-btn.active { background: var(--sidebar-active); color: #fff; font-weight: 700; box-shadow: inset 0 1px 4px rgba(0,0,0,0.25); }
.nav-icon { font-size: 16px; width: 20px; min-width: 20px; text-align: center; }
.nav-label { line-height: 1.3; white-space: normal; }

.sidebar-footer {
  padding-top: 16px; border-top: 1px solid rgba(255,255,255,0.1);
  font-size: 10px; color: rgba(255,255,255,0.5); text-align: center; line-height: 1.6;
}

/* Main */
.medtour-main { flex-grow: 1; padding: 24px 30px; overflow-y: auto; max-width: calc(100vw - 258px); }

/* Header */
.medtour-header {
  display: flex; align-items: flex-start; justify-content: space-between;
  margin-bottom: 22px;
}
.header-title { font-size: 24px; font-weight: 800; letter-spacing: -0.6px; color: var(--text-dark); }
.header-sub   { font-size: 12px; color: var(--text-muted); font-weight: 500; margin-top: 2px; }
.header-right { display: flex; align-items: center; gap: 12px; }

/* Language Toggle */
.lang-switch {
  display: inline-flex; background: #fff; border: 1px solid #e0d8d4;
  border-radius: 24px; padding: 3px;
  box-shadow: 0 1px 4px rgba(0,0,0,0.05);
}
.lang-btn {
  background: transparent; border: none; border-radius: 20px;
  padding: 6px 13px; font-size: 11.5px; font-weight: 700;
  color: #9a8e95; cursor: pointer; transition: all 0.18s ease; outline: none;
}
.lang-btn:hover { color: #1a1118; background: #faf7f5; }
.lang-btn.active { background: var(--sidebar-bg); color: #fff; box-shadow: 0 2px 6px rgba(104,17,63,0.3); }

/* Search */
.search-box {
  display: flex; align-items: center; gap: 8px;
  background: #fff; border: 1px solid #e0d8d4;
  border-radius: 20px; padding: 7px 14px; width: 220px;
  box-shadow: 0 1px 3px rgba(0,0,0,0.04);
}
.search-box input { border: none; outline: none; font-size: 12px; color: var(--text-dark); background: transparent; width: 100%; }

/* KPI Row - 5 cards */
.kpi-row {
  display: grid; grid-template-columns: repeat(5, 1fr);
  gap: 14px; margin-bottom: 20px;
}
.kpi-card {
  border-radius: var(--radius); padding: 18px 20px;
  box-shadow: 0 2px 8px rgba(0,0,0,0.06);
  display: flex; flex-direction: column; justify-content: center; min-height: 95px;
}
.kpi-1 { background: var(--kpi-1); color: #fff; }
.kpi-2 { background: var(--kpi-2); color: #1a1118; }
.kpi-3 { background: var(--kpi-3); color: #fff; }
.kpi-4 { background: var(--kpi-4); color: #fff; }
.kpi-5 { background: var(--kpi-5); color: #fff; }
.kpi-label { font-size: 11px; font-weight: 600; opacity: 0.88; margin-bottom: 6px; }
.kpi-value { font-size: 26px; font-weight: 800; letter-spacing: -0.8px; line-height: 1.1; }
.kpi-sub   { font-size: 10px; opacity: 0.72; margin-top: 2px; }

/* Cards */
.card {
  background: var(--card-bg); border: 1px solid var(--border);
  border-radius: var(--radius); padding: 18px 20px;
  box-shadow: 0 1px 6px rgba(0,0,0,0.04);
}
.card-header {
  display: flex; align-items: center; justify-content: space-between; margin-bottom: 14px;
}
.card-title { font-size: 14px; font-weight: 800; color: var(--text-dark); }
.card-sub   { font-size: 11px; color: var(--text-muted); }

/* Grid layouts */
.grid-3 { display: grid; grid-template-columns: 1.4fr 1fr 1fr; gap: 16px; margin-bottom: 18px; }
.grid-2 { display: grid; grid-template-columns: 1fr 1fr; gap: 16px; margin-bottom: 18px; }
.grid-2-eq { display: grid; grid-template-columns: 1fr 1fr; gap: 16px; }

/* Globe container */
.globe-wrap {
  position: relative; width: 100%; height: 300px;
  background: #090615; border-radius: 10px; overflow: hidden;
}
.globe-legend {
  position: absolute; bottom: 8px; left: 10px; z-index: 10;
  background: rgba(10,8,20,0.80); padding: 5px 10px;
  border-radius: 6px; font-size: 10px; color: #fff;
  display: flex; gap: 12px; pointer-events: none;
}
.leg-dot { width: 8px; height: 8px; border-radius: 50%; display: inline-block; }
.leg-line { width: 14px; height: 2px; display: inline-block; }

/* Referral / Ticket list */
.ref-item {
  display: flex; align-items: center; justify-content: space-between;
  padding: 7px 0; border-bottom: 1px solid #f3ede9; font-size: 12px;
}
.ref-name { font-weight: 700; color: #334155; }
.ref-badge { font-size: 9px; font-weight: 800; padding: 2px 6px; border-radius: 4px; margin-left: 6px; }
.badge-jci { background: #dcfce7; color: #166534; }
.badge-adv { background: #fef9c3; color: #854d0e; }
.ref-val   { font-weight: 700; color: var(--text-muted); }

.ticket-row {
  display: flex; align-items: center; padding: 7px 0;
  border-bottom: 1px solid #f8f4f1; font-size: 11.5px; gap: 8px;
}
.ticket-dot { width: 7px; height: 7px; border-radius: 50%; flex-shrink: 0; }
.dot-green  { background: #10b981; }
.dot-orange { background: #f59e0b; }
.dot-teal   { background: #0d9488; }
.ticket-user { font-weight: 600; color: #334155; flex: 0 0 160px; overflow: hidden; text-overflow: ellipsis; white-space: nowrap; }
.ticket-issue { color: var(--text-muted); flex-grow: 1; }
.ticket-status { padding: 2px 7px; border-radius: 6px; font-size: 9.5px; font-weight: 800; text-transform: uppercase; flex-shrink: 0; }
.ts-pending { background: #fff7ed; color: #c2410c; }
.ts-transit { background: #fce7f3; color: #9d174d; }
.ts-done    { background: #dcfce7; color: #166534; }

.pill-bar { display: flex; gap: 6px; }
.pill {
  border: 1px solid #d1c4c0; background: transparent;
  color: var(--text-muted); border-radius: 20px;
  padding: 4px 11px; font-size: 11px; font-weight: 700; cursor: pointer; transition: all 0.18s;
}
.pill.active { background: var(--accent-orange); border-color: var(--accent-orange); color: #fff; }

.btn-primary {
  background: var(--kpi-1); color: #fff; border: none;
  border-radius: 8px; padding: 9px 14px; font-size: 12px; font-weight: 700;
  width: 100%; cursor: pointer; margin-top: 10px; text-align: center; transition: opacity 0.2s;
}
.btn-primary:hover { opacity: 0.88; }

/* Regression */
.reg-controls {
  display: grid; grid-template-columns: 1.3fr 1fr 1fr 1.3fr 150px;
  gap: 12px; background: #faf6f3; border: 1px solid var(--border);
  border-radius: 10px; padding: 14px; margin-bottom: 18px; align-items: flex-end;
}
.ctrl-label { font-size: 11px; font-weight: 700; color: #4a3f47; margin-bottom: 4px; display: block; }
.eq-box {
  background: #faf6f3; border: 1px solid var(--border);
  border-left: 4px solid var(--kpi-1); border-radius: 8px;
  padding: 12px 16px; margin-bottom: 16px;
}
.eq-label { font-size: 10px; font-weight: 800; text-transform: uppercase; color: var(--kpi-1); margin-bottom: 4px; }
.eq-formula { font-family: 'JetBrains Mono', monospace; font-size: 14px; font-weight: 700; color: var(--text-dark); }
.eq-desc    { font-size: 11.5px; color: var(--text-muted); margin-top: 4px; }

.model-metrics {
  display: grid; grid-template-columns: repeat(6,1fr); gap: 10px; margin-bottom: 16px;
}
.metric-box {
  background: #faf6f3; border: 1px solid var(--border); border-radius: 8px;
  padding: 10px; text-align: center;
}
.metric-val { font-size: 17px; font-weight: 800; }
.metric-lbl { font-size: 10px; color: var(--text-muted); margin-top: 2px; }

.diag-row {
  display: grid; grid-template-columns: repeat(4,1fr); gap: 12px;
  background: #faf6f3; border: 1px solid var(--border);
  border-radius: 10px; padding: 14px; margin-bottom: 16px;
}
.diag-item { display: flex; flex-direction: column; gap: 6px; }
.diag-title { font-size: 11px; font-weight: 700; color: #4a3f47; }
.badge {
  display: inline-flex; align-items: center; gap: 4px;
  padding: 4px 10px; border-radius: 12px; font-size: 10.5px; font-weight: 700;
}
.b-ok   { background: #dcfce7; color: #166534; border: 1px solid #bbf7d0; }
.b-warn { background: #fef9c3; color: #854d0e; border: 1px solid #fde047; }
.b-fail { background: #fee2e2; color: #991b1b; border: 1px solid #fecaca; }
.b-na   { background: #f1f5f9; color: #475569; border: 1px solid #cbd5e1; }

.interp-box {
  background: #fff; border: 1px solid var(--border);
  border-top: 3px solid var(--accent-orange);
  border-radius: 10px; padding: 16px; margin-bottom: 16px;
}
.interp-title { font-size: 14px; font-weight: 800; color: var(--kpi-1); margin-bottom: 10px; }
.caveat-box {
  background: #fff5f5; border-left: 3px solid #dc2626;
  padding: 10px 14px; border-radius: 6px;
  font-size: 11.5px; color: #991b1b; margin-top: 12px;
}

/* Concierge */
.conc-services {
  display: grid; grid-template-columns: repeat(3,1fr); gap: 12px; margin-bottom: 18px;
}
.service-card {
  background: #faf6f3; border: 1px solid var(--border);
  border-radius: 10px; padding: 14px;
}
.service-title { font-size: 12.5px; font-weight: 800; margin-bottom: 5px; }
.service-desc  { font-size: 11px; color: var(--text-muted); line-height: 1.5; }
.flow-track {
  display: flex; align-items: flex-start; gap: 0;
  overflow-x: auto; padding: 10px 0 16px 0; margin-bottom: 18px;
}
.flow-step {
  display: flex; flex-direction: column; align-items: center;
  min-width: 100px; text-align: center;
}
.flow-num {
  width: 36px; height: 36px; border-radius: 50%;
  display: flex; align-items: center; justify-content: center;
  font-size: 14px; font-weight: 800; color: #fff; margin-bottom: 6px;
}
.flow-label { font-size: 10px; font-weight: 700; color: #4a3f47; line-height: 1.3; }
.flow-arrow {
  font-size: 20px; color: var(--accent-orange); padding: 0 4px;
  align-self: flex-start; margin-top: 7px;
}

.fleet-grid {
  display: grid; grid-template-columns: repeat(3,1fr); gap: 10px;
}
.fleet-item {
  display: flex; align-items: flex-start; gap: 10px;
  background: #faf6f3; border: 1px solid var(--border);
  border-radius: 8px; padding: 10px 12px;
}
.fleet-icon { font-size: 20px; flex-shrink: 0; }
.fleet-text { font-size: 11.5px; font-weight: 600; color: #334155; }

/* Business */
.biz-grid { display: grid; grid-template-columns: repeat(2,1fr); gap: 14px; margin-bottom: 16px; }
.biz-card {
  background: #faf6f3; border: 1px solid var(--border);
  border-radius: 10px; padding: 16px;
}
.biz-card-title { font-size: 13px; font-weight: 800; color: var(--kpi-1); margin-bottom: 6px; }
.biz-card-text  { font-size: 11.5px; color: var(--text-muted); line-height: 1.6; }
.value-list { display: flex; flex-direction: column; gap: 6px; margin-top: 8px; }
.value-item {
  display: flex; align-items: flex-start; gap: 8px;
  font-size: 11.5px; color: #334155; padding: 6px 10px;
  background: #fff; border: 1px solid var(--border); border-radius: 6px;
}
.value-check { color: #16a34a; font-weight: 800; flex-shrink: 0; }

/* Calculator */
.calc-inputs {
  display: grid; grid-template-columns: repeat(4,1fr); gap: 12px;
  background: #faf6f3; border: 1px solid var(--border);
  border-radius: 10px; padding: 14px; margin-bottom: 16px;
}
.calc-metrics { display: grid; grid-template-columns: repeat(5,1fr); gap: 12px; margin-bottom: 18px; }
.calc-metric {
  background: #faf6f3; border: 1px solid var(--border);
  border-radius: 10px; padding: 14px; text-align: center;
}
.calc-metric-val { font-size: 20px; font-weight: 800; }
.calc-metric-lbl { font-size: 10px; color: var(--text-muted); font-weight: 700; margin-top: 2px; }
.scen-card { margin-bottom: 8px; border-radius: 6px; padding: 10px 12px; }
.scen-label { font-size: 11px; font-weight: 700; }
.scen-val   { font-size: 15px; font-weight: 800; color: var(--text-dark); }
.scen-sub   { font-size: 10.5px; color: var(--text-muted); }
.disclaimer { font-size: 11px; color: #9a8e95; font-style: italic; margin-top: 10px; }

/* Hotel unavailable notice */
.hotel-notice {
  background: #fff9f0; border: 1px solid #fed7aa;
  border-left: 4px solid var(--accent-orange);
  border-radius: 8px; padding: 14px 18px;
  font-size: 12.5px; color: #92400e;
}

/* DataTables */
.dataTables_wrapper { font-size: 12.5px; color: #334155; }
table.dataTable thead th {
  background: #faf6f3 !important; color: #4a3f47 !important;
  border-bottom: 2px solid var(--border) !important;
  font-size: 11.5px !important; font-weight: 800 !important; text-transform: uppercase !important;
}
table.dataTable tbody tr { background: #fff !important; }
table.dataTable tbody td { border-top: 1px solid #f3ede9 !important; padding: 8px 12px !important; }
table.dataTable tbody tr:hover td { background: #faf6f3 !important; }

/* Accred badges */
.acc-jci  { background: #dcfce7; color: #166534; border: 1px solid #bbf7d0; padding: 3px 8px; border-radius: 10px; font-size: 10px; font-weight: 800; }
.acc-nat  { background: #f1f5f9; color: #475569; border: 1px solid #cbd5e1; padding: 3px 8px; border-radius: 10px; font-size: 10px; font-weight: 800; }
.spec-tag { background: #fff7ed; color: #c2410c; border: 1px solid #fed7aa; padding: 3px 8px; border-radius: 10px; font-size: 10px; font-weight: 800; }
.dest-tag { background: #fef9c3; color: #854d0e; border: 1px solid #fde047; padding: 3px 8px; border-radius: 10px; font-size: 10px; font-weight: 800; }

/* Responsive */
@media (max-width: 1400px) { .kpi-row { grid-template-columns: repeat(3,1fr); } }
@media (max-width: 1100px) {
  .kpi-row { grid-template-columns: repeat(2,1fr); }
  .grid-3  { grid-template-columns: 1fr; }
  .grid-2  { grid-template-columns: 1fr; }
  .reg-controls { grid-template-columns: 1fr; }
  .conc-services { grid-template-columns: repeat(2,1fr); }
  .calc-inputs  { grid-template-columns: repeat(2,1fr); }
  .calc-metrics { grid-template-columns: repeat(3,1fr); }
  .model-metrics { grid-template-columns: repeat(3,1fr); }
  .diag-row      { grid-template-columns: repeat(2,1fr); }
}
"

# 6. UI -----------------------------------------------------------------------
ui <- fluidPage(
  tags$head(
    tags$title("MedTour Analytics – Global Medical Tourism Intelligence"),
    tags$style(HTML(custom_css)),
    tags$script(src = "https://unpkg.com/three@0.160.0/build/three.min.js"),
    tags$script(src = "https://unpkg.com/globe.gl@2.32.2/dist/globe.gl.min.js"),
    tags$script(HTML("
      $(document).ready(function() {
        $(document).on('click', '.nav-btn', function() {
          $('.nav-btn').removeClass('active');
          $(this).addClass('active');
        });
        $(document).on('click', '.pill', function() {
          $(this).closest('.pill-bar').find('.pill').removeClass('active');
          $(this).addClass('active');
        });
      });
    "))
  ),
  div(
    class = "app-wrap",

    # SIDEBAR
    div(
      class = "medtour-sidebar",
      div(
        class = "sidebar-brand",
        div(class = "brand-icon", "🏥"),
        div(
          class = "brand-text",
          tags$h2("MedTour Analytics"),
          tags$p("Global Medical Tourism Intelligence")
        )
      ),
      div(class = "sidebar-nav", uiOutput("ui_sidebar")),
      div(
        class = "sidebar-footer",
        uiOutput("ui_sidebar_lang_status"),
        div("MedTour Analytics v3.0 • Academic & Professional Edition")
      )
    ),

    # MAIN
    div(
      class = "medtour-main",
      # Header
      div(
        class = "medtour-header",
        div(
          div(class = "header-title", uiOutput("ui_page_title", inline = TRUE)),
          div(class = "header-sub",   uiOutput("ui_page_sub",   inline = TRUE))
        ),
        div(
          class = "header-right",
          uiOutput("ui_lang_toggle"),
          div(
            class = "search-box",
            span("🔍"),
            tags$input(type = "text", id = "global_search",
                       placeholder = "Search hospitals, countries...",
                       autocomplete = "off")
          ),
          div(style = "width:36px;height:36px;border-radius:50%;background:#C06436;color:#fff;display:flex;align-items:center;justify-content:center;font-size:17px;", "👨‍⚕️")
        )
      ),
      # Dynamic view
      uiOutput("ui_main_view")
    )
  )
)

# 7. SERVER -------------------------------------------------------------------
server <- function(input, output, session) {

  # --- Reactive state ---
  current_lang    <- reactiveVal("id")
  active_view     <- reactiveVal("overview")
  ticket_filter   <- reactiveVal("all")
  globe_mode      <- reactiveVal("3d")
  reg_model_cache <- reactiveVal(NULL)

  # Translation helper
  t <- function(key) {
    lang <- current_lang()
    val  <- i18n[[lang]][[key]]
    if (is.null(val)) i18n[["id"]][[key]] else val
  }

  # DT language helper
  dt_lang <- function() {
    list(search = t("dt_search"), lengthMenu = t("dt_length"), info = t("dt_info"))
  }

  # Variable label helper
  var_label <- function(col_name) {
    key <- paste0("var_", col_name)
    val <- i18n[[current_lang()]][[key]]
    if (is.null(val)) col_name else val
  }

  # --- Language toggle ---
  observeEvent(input$btn_lang_id, { current_lang("id") })
  observeEvent(input$btn_lang_en, { current_lang("en") })

  output$ui_lang_toggle <- renderUI({
    l <- current_lang()
    div(
      class = "lang-switch",
      actionButton("btn_lang_id", HTML("🇮🇩 Bahasa Indonesia"),
                   class = paste("lang-btn", if (l == "id") "active" else "")),
      actionButton("btn_lang_en", HTML("🇬🇧 English"),
                   class = paste("lang-btn", if (l == "en") "active" else ""))
    )
  })

  output$ui_sidebar_lang_status <- renderUI({
    if (current_lang() == "id") HTML("Bahasa: <b>Indonesia</b>")
    else HTML("Language: <b>English</b>")
  })

  # --- Sidebar nav ---
  output$ui_sidebar <- renderUI({
    v <- active_view(); l <- current_lang()
    items <- list(
      list(id="nav_overview",   icon="⊞",  view="overview",   lbl=t("nav_overview")),
      list(id="nav_regression", icon="📊", view="regression",  lbl=t("nav_regression")),
      list(id="nav_concierge",  icon="🚑", view="concierge",   lbl=t("nav_concierge")),
      list(id="nav_business",   icon="💼", view="business",    lbl=t("nav_business")),
      list(id="nav_hospitals",  icon="🏥", view="hospitals",   lbl=t("nav_hospitals")),
      list(id="nav_tourism",    icon="🏖️", view="tourism",    lbl=t("nav_tourism")),
      list(id="nav_procedures", icon="🩺", view="procedures",  lbl=t("nav_procedures"))
    )
    tagList(lapply(items, function(item) {
      actionButton(item$id,
        tagList(span(class="nav-icon", item$icon), span(class="nav-label", item$lbl)),
        class = paste("nav-btn", if (v == item$view) "active" else ""))
    }))
  })

  # Nav handlers
  observeEvent(input$nav_overview,   { active_view("overview") })
  observeEvent(input$nav_regression, { active_view("regression") })
  observeEvent(input$nav_concierge,  { active_view("concierge") })
  observeEvent(input$nav_business,   { active_view("business") })
  observeEvent(input$nav_hospitals,  { active_view("hospitals") })
  observeEvent(input$nav_tourism,    { active_view("tourism") })
  observeEvent(input$nav_procedures, { active_view("procedures") })

  # Page titles
  output$ui_page_title <- renderUI({
    view_key <- paste0("nav_", active_view())
    t(view_key)
  })
  output$ui_page_sub <- renderUI({
    view_key <- paste0("sub_", active_view())
    t(view_key)
  })

  # --- Main view router ---
  output$ui_main_view <- renderUI({
    v <- active_view()
    if      (v == "overview")   render_overview()
    else if (v == "regression") render_regression()
    else if (v == "concierge")  render_concierge()
    else if (v == "business")   render_business()
    else if (v == "hospitals")  render_hospitals()
    else if (v == "tourism")    render_tourism()
    else if (v == "procedures") render_procedures()
  })

  # ===========================================================================
  # 7.1 OVERVIEW
  # ===========================================================================
  render_overview <- function() {
    l <- current_lang()
    tagList(
      # 5 KPI Cards
      div(
        class = "kpi-row",
        div(class="kpi-card kpi-1",
            div(class="kpi-label", t("kpi_tourists")),
            div(class="kpi-value", paste0(round(kpi_total_patients/1e6,2),"M")),
            div(class="kpi-sub", if(l=="id") "Total dari 12 negara hub" else "Total from 12 hub nations")),
        div(class="kpi-card kpi-2",
            div(class="kpi-label", t("kpi_countries")),
            div(class="kpi-value", kpi_total_countries),
            div(class="kpi-sub", if(l=="id") "Negara hub medis" else "Medical hub nations")),
        div(class="kpi-card kpi-3",
            div(class="kpi-label", t("kpi_hospitals")),
            div(class="kpi-value", kpi_total_hospitals),
            div(class="kpi-sub", paste0(kpi_total_jci, if(l=="id") " RS JCI Accredited" else " JCI Accredited"))),
        div(class="kpi-card kpi-4",
            div(class="kpi-label", t("kpi_destinations")),
            div(class="kpi-value", kpi_total_destinations),
            div(class="kpi-sub", if(l=="id") "Destinasi wisata pemulihan" else "Recovery destinations")),
        div(class="kpi-card kpi-5",
            div(class="kpi-label", t("kpi_procedures")),
            div(class="kpi-value", kpi_total_procedures),
            div(class="kpi-sub", if(l=="id") "Jenis tindakan medis" else "Types of medical procedures"))
      ),

      # Row 2: Trend chart | Donut | Referral list
      div(
        class = "grid-3",
        div(class="card",
            div(class="card-header",
                span(class="card-title", t("trend_title")),
                span(class="card-sub", if(l=="id") "Data Aktual" else "Actual Data")),
            plotlyOutput("chart_trend", height="200px")),
        div(class="card",
            div(class="card-header",
                span(class="card-title", t("specialty_dist_title")),
                span(class="card-sub", if(l=="id") "26 Prosedur" else "26 Procedures")),
            plotlyOutput("chart_donut", height="200px")),
        div(class="card",
            div(class="card-header",
                span(class="card-title", t("referral_title")),
                span(style="font-size:11px;color:#10b981;font-weight:700;", "● Live")),
            div(
              div(class="ref-item",
                  div(class="ref-name","Bumrungrad International",span(class="ref-badge badge-jci","JCI")),
                  span(class="ref-val","+$8.4k")),
              div(class="ref-item",
                  div(class="ref-name","Severance Hospital Seoul",span(class="ref-badge badge-adv","JCI")),
                  span(class="ref-val","+$5.2k")),
              div(class="ref-item",
                  div(class="ref-name","Gleneagles KL",span(class="ref-badge badge-jci","JCI")),
                  span(class="ref-val","+$3.8k")),
              div(class="ref-item",
                  div(class="ref-name","Apollo Hospital Delhi",span(class="ref-badge badge-jci","JCI")),
                  span(class="ref-val","+$2.9k")),
              div(class="ref-item",
                  div(class="ref-name","Acibadem Istanbul",span(class="ref-badge badge-jci","JCI")),
                  span(class="ref-val","+$4.1k"))
            ),
            actionButton("btn_to_hospitals", t("btn_hospitals"), class="btn-primary"))
      ),

      # Row 3: Ticket dispatch | 3D Globe
      div(
        class = "grid-2",
        # Dispatch tickets
        div(class="card",
            div(class="card-header",
                span(class="card-title", t("ticket_title")),
                div(class="pill-bar",
                    actionButton("pill_all",       t("pill_all"),       class=paste("pill",if(ticket_filter()=="all") "active" else "")),
                    actionButton("pill_airport",   t("pill_airport"),   class=paste("pill",if(ticket_filter()=="airport") "active" else "")),
                    actionButton("pill_outpatient",t("pill_outpatient"),class=paste("pill",if(ticket_filter()=="outpatient") "active" else "")),
                    actionButton("pill_recovery",  t("pill_recovery"),  class=paste("pill",if(ticket_filter()=="recovery") "active" else ""))
                )
            ),
            uiOutput("ui_tickets")),

        # 3D Globe
        div(class="card",
            div(class="card-header",
                span(class="card-title", t("globe_title")),
                div(class="pill-bar",
                    actionButton("btn_3d", t("btn_3d"), class=paste("pill",if(globe_mode()=="3d")"active" else "")),
                    actionButton("btn_2d", t("btn_2d"), class=paste("pill",if(globe_mode()=="2d")"active" else ""))
                )
            ),
            uiOutput("ui_globe_map"))
      )
    )
  }

  # Ticket filter
  observeEvent(input$pill_all,        { ticket_filter("all") })
  observeEvent(input$pill_airport,    { ticket_filter("airport") })
  observeEvent(input$pill_outpatient, { ticket_filter("outpatient") })
  observeEvent(input$pill_recovery,   { ticket_filter("recovery") })

  output$ui_tickets <- renderUI({
    f <- ticket_filter(); l <- current_lang()
    items <- list(
      list(type="airport",    dot="dot-orange", user="jessica.smith@travel.com",
           issue=if(l=="id")"Penjemputan Bandara WAV (Seoul)" else "Airport WAV Pickup (Seoul)",
           status="Pending", scls="ts-pending"),
      list(type="outpatient", dot="dot-teal", user="david.jones78@gmail.com",
           issue=if(l=="id")"Antar-Jemput Rawat Jalan (KL)" else "Outpatient Clinic Shuttle (KL)",
           status="Transit", scls="ts-transit"),
      list(type="recovery",   dot="dot-green", user="emily.wilson9@outlook.com",
           issue=if(l=="id")"Pengantaran Resor Pemulihan" else "Recovery Sanctuary Transit",
           status="Done", scls="ts-done"),
      list(type="airport",    dot="dot-orange", user="andrew.johnson@corp.id",
           issue=if(l=="id")"Transfer Medis Darurat" else "Emergency Medical Transfer",
           status="Pending", scls="ts-pending")
    )
    if (f != "all") items <- Filter(function(x) x$type == f, items)
    tagList(lapply(items, function(it) {
      div(class="ticket-row",
          div(class=paste("ticket-dot", it$dot)),
          div(class="ticket-user", it$user),
          div(class="ticket-issue", it$issue),
          span(class=paste("ticket-status", it$scls), it$status))
    }))
  })

  # Globe mode
  observeEvent(input$btn_3d, { globe_mode("3d") })
  observeEvent(input$btn_2d, { globe_mode("2d") })

  # Globe data builders
  build_nodes_json <- function(lang) {
    rs_cnt <- as.data.frame(table(df_rs$negara)); names(rs_cnt) <- c("negara","hospitals")
    nodes <- merge(hub_coords, rs_cnt, by="negara", all.x=TRUE)
    nodes$hospitals[is.na(nodes$hospitals)] <- 0
    idn <- data.frame(negara="Indonesia", negara_en="Indonesia",
                      lat=origin_hub$lat, lng=origin_hub$lng, hub_city="Jakarta",
                      specialty_id="Pusat Asal Pasien", specialty_en="Patient Origin Hub",
                      hospitals=0, stringsAsFactors=FALSE)
    nodes <- rbind(nodes, idn)
    nodes$name_disp    <- if(lang=="id") nodes$negara    else nodes$negara_en
    nodes$spec_disp    <- if(lang=="id") nodes$specialty_id else nodes$specialty_en
    nodes$rs_lbl       <- if(lang=="id") "Mitra RS" else "Partner Hospitals"
    nodes$spec_lbl     <- if(lang=="id") "Spesialisasi" else "Specialty"
    nodes$color        <- ifelse(nodes$negara=="Indonesia","#145B66","#F28C28")
    toJSON(nodes, dataframe="rows")
  }
  build_arcs_json <- function() {
    arcs <- list()
    color_pool <- list(
      list("rgba(242,140,40,0.9)","rgba(139,13,55,0.9)"),
      list("rgba(20,91,102,0.9)","rgba(242,140,40,0.9)"),
      list("rgba(192,100,54,0.9)","rgba(20,91,102,0.9)")
    )
    for (i in seq_len(nrow(hub_coords))) {
      cp <- color_pool[[(( i-1) %% length(color_pool)) + 1]]
      arcs[[length(arcs)+1]] <- list(
        startLat=origin_hub$lat, startLng=origin_hub$lng,
        endLat=hub_coords$lat[i], endLng=hub_coords$lng[i], color=cp)
    }
    cross <- list(c("Mesir","Turki"),c("Turki","Jerman"),c("Korea Selatan","Jepang"),
                  c("Malaysia","Singapura"),c("India","Thailand"),c("Meksiko","Thailand"))
    for (p in cross) {
      c1 <- hub_coords[hub_coords$negara==p[1],]; c2 <- hub_coords[hub_coords$negara==p[2],]
      if (nrow(c1)>0 && nrow(c2)>0)
        arcs[[length(arcs)+1]] <- list(
          startLat=c1$lat[1],startLng=c1$lng[1],
          endLat=c2$lat[1],endLng=c2$lng[1],
          color=list("rgba(242,140,40,0.75)","rgba(20,91,102,0.75)"))
    }
    toJSON(arcs, auto_unbox=TRUE)
  }

  output$ui_globe_map <- renderUI({
    if (globe_mode() == "2d") {
      plotlyOutput("chart_2d_map", height="300px")
    } else {
      lang  <- current_lang()
      n_json <- build_nodes_json(lang)
      a_json <- build_arcs_json()
      tagList(
        div(
          class = "globe-wrap",
          tags$div(id="globeViz", style="width:100%;height:100%;"),
          div(
            class = "globe-legend",
            div(style="display:flex;align-items:center;gap:5px;",
                span(class="leg-dot", style="background:#145B66;"),
                if(lang=="id") "Indonesia" else "Indonesia"),
            div(style="display:flex;align-items:center;gap:5px;",
                span(class="leg-dot", style="background:#F28C28;"),
                t("globe_legend_hub")),
            div(style="display:flex;align-items:center;gap:5px;",
                span(class="leg-line", style="background:#8B0D37;"),
                t("globe_legend_route"))
          )
        ),
        tags$script(HTML(paste0("
setTimeout(function() {
  var elem = document.getElementById('globeViz');
  if (!elem || typeof Globe === 'undefined') return;
  elem.innerHTML = '';
  var nodesData = ", n_json, ";
  var arcsData = ", a_json, ";
  var w = elem.clientWidth || 500, h = elem.clientHeight || 300;
  var globe = Globe()(elem)
    .width(w).height(h)
    .globeImageUrl('https://unpkg.com/three-globe@2.31.1/example/img/earth-night.jpg')
    .bumpImageUrl('https://unpkg.com/three-globe@2.31.1/example/img/earth-topology.png')
    .backgroundColor('rgba(9,6,21,1)')
    .atmosphereColor('#F28C28')
    .atmosphereAltitude(0.20)
    .pointsData(nodesData)
    .pointAltitude(0.016)
    .pointRadius(0.55)
    .pointColor(d => d.color || '#F28C28')
    .pointLabel(d => `<div style='background:rgba(104,17,63,0.95);padding:8px 12px;border-radius:8px;border:1px solid #F28C28;color:#fff;font-family:sans-serif;min-width:160px;'><b style='color:#F28C28;font-size:12px;'>${d.name_disp} (${d.hub_city})</b><br/><span style='font-size:11px;'>${d.rs_lbl}: <b>${d.hospitals}</b></span><br/><span style='color:#7dd3fc;font-size:10.5px;'>${d.spec_lbl}: ${d.spec_disp}</span></div>`)
    .ringsData(nodesData)
    .ringColor(() => t => 'rgba(242,140,40,' + (1-t) + ')')
    .ringMaxRadius(3.5).ringPropagationSpeed(1.4).ringRepeatPeriod(1500)
    .arcsData(arcsData)
    .arcColor('color').arcAltitude(0.28).arcStroke(0.6)
    .arcDashLength(0.4).arcDashGap(2.5)
    .arcDashInitialGap(() => Math.random()*3)
    .arcDashAnimateTime(2000);
  globe.controls().autoRotate = true;
  globe.controls().autoRotateSpeed = 0.7;
  globe.pointOfView({lat:18, lng:85, altitude:2.5});
  window.addEventListener('resize', () => { if(elem && globe) globe.width(elem.clientWidth).height(elem.clientHeight); });
}, 180);
        ")))
      )
    }
  })

  output$chart_2d_map <- renderPlotly({
    iso_map <- data.frame(
      negara = c("China","India","Jepang","Jerman","Korea Selatan","Malaysia",
                 "Meksiko","Mesir","Singapura","Swiss","Thailand","Turki","Indonesia"),
      iso = c("CHN","IND","JPN","DEU","KOR","MYS","MEX","EGY","SGP","CHE","THA","TUR","IDN"),
      val = c(rep(1,12),2)
    )
    plot_geo(iso_map) %>%
      add_trace(z=~val, locations=~iso, text=~negara,
                colorscale=list(c(0,"#F28C28"),c(1,"#145B66")),
                showscale=FALSE, marker=list(line=list(color="#fff",width=0.6))) %>%
      layout(
        geo=list(showframe=FALSE,showcoastlines=FALSE,
                 projection=list(type="natural earth"),
                 bgcolor="transparent",landcolor="#e8e0d8",
                 showland=TRUE,countrycolor="#fff",showcountries=TRUE),
        margin=list(l=0,r=0,t=0,b=0), paper_bgcolor="transparent"
      ) %>% config(displayModeBar=FALSE)
  })

  # Row 2 charts
  output$chart_trend <- renderPlotly({
    yrs <- c(2017,2018,2019,2020,2021,2022,2023,2024,2025)
    get_v <- function(cn) vapply(yrs, function(y) {
      s <- df_wisatawan[df_wisatawan$negara==cn & df_wisatawan$tahun==y,"jumlah_wisatawan_medis"]
      if (length(s)>0) s[1]/1000 else 0
    }, numeric(1))
    l <- current_lang()
    plot_ly(x=paste0("'",substr(yrs,3,4))) %>%
      add_bars(y=get_v("Thailand"), name="Thailand", marker=list(color="#F28C28")) %>%
      add_bars(y=get_v("Korea Selatan"), name=if(l=="id")"Korea Sel." else "S. Korea", marker=list(color="#145B66")) %>%
      add_bars(y=get_v("Malaysia"),  name="Malaysia",  marker=list(color="#8B0D37")) %>%
      layout(barmode="group", bargap=0.25, bargroupgap=0.1,
             xaxis=list(title="",tickfont=list(size=10,color="#7a6e78")),
             yaxis=list(title=t("trend_yaxis"),tickfont=list(size=9,color="#7a6e78"),gridcolor="#f0e8e3"),
             legend=list(orientation="h",x=0,y=1.15,font=list(size=9)),
             paper_bgcolor="transparent", plot_bgcolor="transparent",
             margin=list(l=35,r=5,t=8,b=20)) %>% config(displayModeBar=FALSE)
  })

  output$chart_donut <- renderPlotly({
    spec_cnt <- as.data.frame(table(df_tindakan$bidang))
    spec_cnt <- spec_cnt[order(-spec_cnt$Freq),]
    top4 <- head(spec_cnt,4); other <- sum(spec_cnt$Freq)-sum(top4$Freq)
    lbls <- c(as.character(top4$Var1), if(current_lang()=="id")"Lainnya" else "Others")
    vals <- c(top4$Freq, other)
    colors_d <- c("#F28C28","#8B0D37","#145B66","#C06436","#cbd5e1")
    plot_ly(labels=lbls,values=vals,type="pie",hole=0.65,
            marker=list(colors=colors_d,line=list(color="#fff",width=2)),
            textinfo="none",hoverinfo="label+value") %>%
      layout(
        annotations=list(list(text=paste0("<b>",kpi_total_procedures,"</b><br><span style='font-size:9px;color:#7a6e78;'>",
                                           if(current_lang()=="id")"PROSEDUR" else "PROCEDURES","</span>"),
                               x=0.5,y=0.5,font=list(size=14,color="#1a1118"),showarrow=FALSE)),
        showlegend=TRUE,
        legend=list(orientation="h",y=-0.15,font=list(size=8)),
        paper_bgcolor="transparent", plot_bgcolor="transparent",
        margin=list(l=5,r=5,t=5,b=5)) %>% config(displayModeBar=FALSE)
  })

  # Navigate to hospitals
  observeEvent(input$btn_to_hospitals, { active_view("hospitals") })

  # ===========================================================================
  # 7.2 REGRESSION
  # ===========================================================================
  render_regression <- function() {
    l <- current_lang()
    cur_ds    <- isolate(input$sel_ds)
    cur_mtype <- isolate(input$sel_mtype)
    if (is.null(cur_ds))    cur_ds    <- "panel"
    if (is.null(cur_mtype)) cur_mtype <- "multiple"

    ds_choices <- if(l=="id") {
      c("Panel Gabungan (Wisatawan × RS & Destinasi, N=44)"="panel",
        "Agregat Tingkat Negara (Cross-Section, N=12)"="country",
        "Tren Historis (Time-Series, N=44)"="trend")
    } else {
      c("Combined Panel (Tourists × Hospitals & Destinations, N=44)"="panel",
        "Country-Level Aggregates (Cross-Section, N=12)"="country",
        "Historical Time Trend (Time-Series, N=44)"="trend")
    }
    mtype_choices <- if(l=="id") {
      c("Regresi Linear Sederhana"="simple","Regresi Linear Berganda"="multiple")
    } else {
      c("Simple Linear Regression"="simple","Multiple Linear Regression"="multiple")
    }

    tagList(
      div(class="card",
          h2(style="font-size:16px;font-weight:800;color:#68113F;margin-bottom:4px;", t("reg_title")),
          p(style="font-size:12.5px;color:#7a6e78;margin:0 0 16px 0;", t("reg_sub")),

          div(class="reg-controls",
              div(tags$label(class="ctrl-label", t("reg_ds_lbl")),
                  selectInput("sel_ds",NULL,choices=ds_choices,selected=cur_ds,width="100%")),
              div(tags$label(class="ctrl-label", t("reg_model_lbl")),
                  radioButtons("sel_mtype",NULL,choices=mtype_choices,selected=cur_mtype,inline=FALSE)),
              div(tags$label(class="ctrl-label", t("reg_y_lbl")),
                  uiOutput("ui_y_sel")),
              div(tags$label(class="ctrl-label", t("reg_x_lbl")),
                  uiOutput("ui_x_sel")),
              div(actionButton("btn_run_reg", t("reg_btn"),
                               class="btn-primary", style="height:38px;margin-top:0;"))
          ),

          # Descriptive stats
          h3(style="font-size:12.5px;font-weight:800;color:#145B66;margin-bottom:8px;", t("desc_stat_title")),
          DTOutput("tbl_desc_stats"),
          tags$br(),

          # Results
          uiOutput("ui_reg_results")
      )
    )
  }

  active_reg_data <- reactive({
    ds <- input$sel_ds
    if (is.null(ds) || ds=="panel") df_reg_panel
    else if (ds=="country") df_reg_country
    else df_reg_trend
  })

  output$ui_y_sel <- renderUI({
    df  <- active_reg_data()
    nms <- names(df)[vapply(df,is.numeric,logical(1))]
    choices <- setNames(nms, vapply(nms,var_label,character(1)))
    cur <- isolate(input$reg_y)
    if (is.null(cur)||!cur%in%nms) cur <- nms[1]
    selectInput("reg_y",NULL,choices=choices,selected=cur,width="100%")
  })

  output$ui_x_sel <- renderUI({
    df  <- active_reg_data()
    nms <- names(df)[vapply(df,is.numeric,logical(1))]
    y   <- input$reg_y; if(is.null(y)||!y%in%nms) y <- nms[1]
    avx <- nms[nms!=y]
    choices <- setNames(avx, vapply(avx,var_label,character(1)))
    mtype <- input$sel_mtype; if(is.null(mtype)) mtype <- "multiple"
    cur_x <- isolate(input$reg_x)
    if (mtype=="simple") {
      sel <- if(!is.null(cur_x)&&cur_x[1]%in%avx) cur_x[1] else avx[1]
      selectInput("reg_x",NULL,choices=choices,selected=sel,width="100%")
    } else {
      sel <- if(!is.null(cur_x)&&all(cur_x%in%avx)) cur_x else head(avx,min(3,length(avx)))
      selectizeInput("reg_x",NULL,choices=choices,selected=sel,multiple=TRUE,width="100%")
    }
  })

  output$tbl_desc_stats <- renderDT({
    df  <- active_reg_data()
    nms <- names(df)[vapply(df,is.numeric,logical(1))]
    rows <- lapply(nms, function(col) {
      v <- df[[col]][!is.na(df[[col]])]
      data.frame(Variable=var_label(col), N=length(v),
                 Mean=round(mean(v),2), SD=round(sd(v),2),
                 Median=round(median(v),2),
                 Min=round(min(v),2), Max=round(max(v),2),
                 stringsAsFactors=FALSE)
    })
    stat_df <- do.call(rbind,rows)
    if (current_lang()=="en") names(stat_df) <- c("Variable","N","Mean","Std Dev","Median","Min","Max")
    datatable(stat_df, options=list(pageLength=5,dom="tip",language=dt_lang()), rownames=FALSE)
  })

  # Regression engine
  fit_regression <- function() {
    df <- active_reg_data()
    nms <- names(df)[vapply(df,is.numeric,logical(1))]
    y_col <- input$reg_y; x_cols <- input$reg_x
    if (is.null(y_col)||!y_col%in%nms) y_col <- nms[1]
    if (is.null(x_cols)||length(x_cols)==0) {
      avx <- setdiff(nms,y_col)
      x_cols <- head(avx, if(identical(input$sel_mtype,"simple")) 1 else 2)
    }
    sub_df <- na.omit(df[,c(y_col,x_cols),drop=FALSE])
    if (nrow(sub_df)<(length(x_cols)+2))
      return(list(error=if(current_lang()=="id")"Observasi tidak mencukupi untuk model regresi." else "Insufficient observations for regression model."))
    f   <- as.formula(paste(y_col,"~",paste(x_cols,collapse="+")))
    fit <- tryCatch(lm(f,data=sub_df), error=function(e) NULL)
    if (is.null(fit)) return(list(error=if(current_lang()=="id")"Gagal mengestimasi model." else "Failed to fit model."))
    sm <- summary(fit)
    cf <- sm$coefficients
    ci <- tryCatch(confint(fit), error=function(e) matrix(NA,nrow=nrow(cf),ncol=2))

    # VIF (manual)
    calc_vif <- function(model) {
      X <- model.matrix(model)
      if (colnames(X)[1]=="(Intercept)") X <- X[,-1,drop=FALSE]
      if (ncol(X)<2) return(setNames(c(1.0),colnames(X)[1]))
      vifs <- numeric(ncol(X)); names(vifs) <- colnames(X)
      for (i in seq_along(vifs)) {
        r2i <- summary(lm(X[,i]~X[,-i,drop=FALSE]))$r.squared
        vifs[i] <- if(r2i>=0.9999) 999 else 1/(1-r2i)
      }
      vifs
    }
    # Breusch-Pagan
    calc_bp <- function(model) {
      res <- residuals(model); fv <- fitted(model); e2 <- res^2; s2 <- mean(e2)
      if (s2<1e-12) return(list(statistic=0,p.value=1))
      f_sub <- lm((e2/s2)~fv); ess <- sum((fitted(f_sub)-mean(e2/s2))^2)
      lm_s <- ess/2; pval <- 1-pchisq(lm_s,df=1)
      list(statistic=lm_s,p.value=pval)
    }
    # Durbin-Watson
    calc_dw <- function(model) {
      res <- residuals(model)
      if(length(res)<3) return(list(statistic=NA))
      list(statistic=sum(diff(res)^2)/sum(res^2))
    }
    f_stat <- sm$fstatistic[1]; f_df1 <- sm$fstatistic[2]; f_df2 <- sm$fstatistic[3]
    f_pval <- if(!is.null(sm$fstatistic)) 1-pf(f_stat,f_df1,f_df2) else NA

    list(
      model=fit, summary=sm, data=sub_df, y_col=y_col, x_cols=x_cols,
      n_obs=nrow(sub_df), r2=sm$r.squared, adj_r2=sm$adj.r.squared,
      f_stat=f_stat, f_pval=f_pval, rse=sm$sigma, coefs=cf, ci=ci,
      vifs=tryCatch(calc_vif(fit),error=function(e) rep(NA,length(x_cols))),
      bp=tryCatch(calc_bp(fit),error=function(e) list(statistic=NA,p.value=NA)),
      sw=tryCatch(shapiro.test(residuals(fit)),error=function(e) list(statistic=NA,p.value=NA)),
      dw=tryCatch(calc_dw(fit),error=function(e) list(statistic=NA))
    )
  }

  observeEvent(input$btn_run_reg, { reg_model_cache(fit_regression()) }, ignoreNULL=FALSE)
  reg_engine <- reactive({
    m <- reg_model_cache()
    if (is.null(m)) { m <- fit_regression(); reg_model_cache(m) }
    m
  })

  output$ui_reg_results <- renderUI({
    res <- reg_engine(); req(res)
    if (!is.null(res$error)) return(div(style="background:#fee2e2;border-radius:8px;padding:12px;color:#991b1b;", res$error))
    l <- current_lang()
    cf <- res$coefs

    # Build equation string
    b0 <- sprintf("%.4f",cf[1,1])
    terms_str <- paste(vapply(2:nrow(cf), function(i) {
      bv <- cf[i,1]; sgn <- if(bv>=0)" + " else " - "
      paste0(sgn, sprintf("%.4f",abs(bv)), "·", var_label(rownames(cf)[i]))
    }, character(1)), collapse="")
    y_disp <- var_label(res$y_col)
    eq_str <- paste0("Ŷ(",y_disp,") = ",b0,terms_str)

    tagList(
      # Equation
      div(class="eq-box",
          div(class="eq-label", t("reg_eq_title")),
          div(class="eq-formula", eq_str),
          div(class="eq-desc", uiOutput("ui_eq_desc"))
      ),

      # Model summary
      h3(style="font-size:12.5px;font-weight:800;color:#68113F;margin:14px 0 8px 0;", t("reg_sum_title")),
      div(class="model-metrics",
          div(class="metric-box", div(class="metric-val",style="color:#68113F;",res$n_obs), div(class="metric-lbl",t("lbl_n_obs"))),
          div(class="metric-box", div(class="metric-val",style="color:#F28C28;",sprintf("%.4f",res$r2)), div(class="metric-lbl","R²")),
          div(class="metric-box", div(class="metric-val",style="color:#C06436;",sprintf("%.4f",res$adj_r2)), div(class="metric-lbl",t("lbl_adj_r2"))),
          div(class="metric-box", div(class="metric-val",style="color:#145B66;",sprintf("%.2f",res$f_stat)), div(class="metric-lbl",t("lbl_f_stat"))),
          div(class="metric-box", div(class="metric-val",style="color:#8B0D37;",
                                       if(is.na(res$f_pval))"NA" else if(res$f_pval<0.001)"<0.001" else sprintf("%.4f",res$f_pval)),
              div(class="metric-lbl",t("lbl_f_pval"))),
          div(class="metric-box", div(class="metric-val",style="color:#334155;",sprintf("%.2f",res$rse)), div(class="metric-lbl",t("lbl_rse")))
      ),

      # Coefficient table
      h3(style="font-size:12.5px;font-weight:800;color:#68113F;margin:0 0 8px 0;", t("reg_coef_title")),
      DTOutput("tbl_coef"),
      tags$br(),

      # 5 plots (2+2+1 layout)
      div(class="grid-2",
          div(class="card",style="padding:12px;",
              div(style="font-size:11.5px;font-weight:800;color:#334155;margin-bottom:8px;",t("reg_p1_title")),
              plotlyOutput("plt_scatter",height="240px")),
          div(class="card",style="padding:12px;",
              div(style="font-size:11.5px;font-weight:800;color:#334155;margin-bottom:8px;",t("reg_p2_title")),
              plotlyOutput("plt_actual_pred",height="240px"))
      ),
      div(class="grid-2",
          div(class="card",style="padding:12px;",
              div(style="font-size:11.5px;font-weight:800;color:#334155;margin-bottom:8px;",t("reg_p3_title")),
              plotlyOutput("plt_residuals",height="240px")),
          div(class="card",style="padding:12px;",
              div(style="font-size:11.5px;font-weight:800;color:#334155;margin-bottom:8px;",t("reg_p4_title")),
              plotlyOutput("plt_qq",height="240px"))
      ),
      div(class="card",style="padding:12px;margin-bottom:14px;",
          div(style="font-size:11.5px;font-weight:800;color:#334155;margin-bottom:8px;",t("reg_p5_title")),
          plotlyOutput("plt_forest",height="180px")),

      # Diagnostics
      h3(style="font-size:12.5px;font-weight:800;color:#145B66;margin:0 0 8px 0;", t("reg_diag_title")),
      div(class="diag-row",
          uiOutput("ui_diag_vif"), uiOutput("ui_diag_bp"),
          uiOutput("ui_diag_sw"),  uiOutput("ui_diag_dw")),

      # Interpretation
      div(class="interp-box",
          div(class="interp-title", t("reg_interp_title")),
          uiOutput("ui_reg_narrative"))
    )
  })

  output$ui_eq_desc <- renderUI({
    res <- reg_engine(); req(res$coefs)
    cf  <- res$coefs
    preds <- paste(vapply(rownames(cf)[-1],var_label,character(1)),collapse=", ")
    b0_v  <- sprintf("%.4f",cf[1,1])
    if (current_lang()=="id")
      HTML(paste0("Model memperkirakan nilai <b>",var_label(res$y_col),"</b> dimulai dari konstanta <b>",b0_v,"</b>, dipengaruhi oleh: <i>",preds,"</i>."))
    else
      HTML(paste0("Model estimates <b>",var_label(res$y_col),"</b> from baseline intercept <b>",b0_v,"</b>, adjusted by predictors: <i>",preds,"</i>."))
  })

  output$tbl_coef <- renderDT({
    res <- reg_engine(); req(res$coefs)
    cf <- as.data.frame(res$coefs); ci <- as.data.frame(res$ci)
    l  <- current_lang()
    stars <- vapply(cf[,4], function(p) {
      if(is.na(p)) "ns"
      else if(p<0.001) if(l=="id") "*** (p<0.001)" else "*** (p<0.001)"
      else if(p<0.01)  if(l=="id") "** (p<0.01)"  else "** (p<0.01)"
      else if(p<0.05)  if(l=="id") "* (p<0.05)"   else "* (p<0.05)"
      else if(p<0.1)   if(l=="id") ". (p<0.10)"   else ". (p<0.10)"
      else             if(l=="id") "ns (tdk sig.)" else "ns (not sig.)"
    }, character(1))
    tdf <- data.frame(
      A=vapply(rownames(cf),var_label,character(1)),
      B=sprintf("%.4f",cf[,1]), C=sprintf("%.4f",cf[,2]),
      D=sprintf("%.3f",cf[,3]), E=sprintf("%.4f",cf[,4]),
      F2=sprintf("%.4f",ci[,1]), G=sprintf("%.4f",ci[,2]),
      H=stars, stringsAsFactors=FALSE, check.names=FALSE
    )
    names(tdf) <- c(t("col_variable"),t("col_coef"),t("col_se"),t("col_t"),
                    t("col_p"),t("col_ci_low"),t("col_ci_high"),t("col_sig"))
    datatable(tdf,options=list(pageLength=10,dom="tip",language=dt_lang()),rownames=FALSE)
  })

  # 5 regression plots
  output$plt_scatter <- renderPlotly({
    res <- reg_engine(); req(res$model)
    df  <- res$data; y_col <- res$y_col; x_col <- res$x_cols[1]
    xv  <- df[[x_col]]; yv <- df[[y_col]]
    xseq <- seq(min(xv,na.rm=TRUE),max(xv,na.rm=TRUE),length.out=100)
    nd   <- data.frame(setNames(list(xseq),x_col))
    if (length(res$x_cols)>1) for(ox in res$x_cols[-1]) nd[[ox]] <- mean(df[[ox]],na.rm=TRUE)
    prd  <- predict(res$model,newdata=nd,interval="confidence")
    l    <- current_lang()
    plot_ly() %>%
      add_ribbons(x=xseq,ymin=prd[,"lwr"],ymax=prd[,"upr"],
                  name=if(l=="id")"Pita 95% CI" else "95% CI Band",
                  fillcolor="rgba(242,140,40,0.18)",line=list(color="transparent")) %>%
      add_lines(x=xseq,y=prd[,"fit"],name=if(l=="id")"Garis Regresi" else "Regression Line",
                line=list(color="#8B0D37",width=2.5)) %>%
      add_markers(x=xv,y=yv,name=if(l=="id")"Data Aktual" else "Actual Data",
                  marker=list(color="#145B66",size=7,line=list(color="#fff",width=1))) %>%
      layout(xaxis=list(title=var_label(x_col),tickfont=list(size=10)),
             yaxis=list(title=var_label(y_col),tickfont=list(size=10)),
             legend=list(orientation="h",y=1.15,font=list(size=9)),
             margin=list(l=40,r=5,t=5,b=30),
             paper_bgcolor="transparent",plot_bgcolor="transparent") %>% config(displayModeBar=FALSE)
  })

  output$plt_actual_pred <- renderPlotly({
    res <- reg_engine(); req(res$model)
    act <- res$data[[res$y_col]]; pred <- fitted(res$model)
    rng <- range(c(act,pred),na.rm=TRUE); l <- current_lang()
    plot_ly() %>%
      add_lines(x=rng,y=rng,name=if(l=="id")"Garis 45° Ideal" else "Ideal 45° Line",
                line=list(color="#cbd5e1",dash="dash",width=1.5)) %>%
      add_markers(x=act,y=pred,name=if(l=="id")"Prediksi Model" else "Model Predictions",
                  marker=list(color="#F28C28",size=7,line=list(color="#8B0D37",width=1))) %>%
      layout(xaxis=list(title=if(l=="id")"Nilai Aktual" else "Actual Value",tickfont=list(size=10)),
             yaxis=list(title=if(l=="id")"Nilai Prediksi" else "Predicted Value",tickfont=list(size=10)),
             legend=list(orientation="h",y=1.15,font=list(size=9)),
             margin=list(l=40,r=5,t=5,b=30),
             paper_bgcolor="transparent",plot_bgcolor="transparent") %>% config(displayModeBar=FALSE)
  })

  output$plt_residuals <- renderPlotly({
    res <- reg_engine(); req(res$model)
    fv <- fitted(res$model); rv <- residuals(res$model); l <- current_lang()
    plot_ly() %>%
      add_lines(x=range(fv),y=c(0,0),name="Zero Line",
                line=list(color="#8B0D37",dash="dash",width=1.5)) %>%
      add_markers(x=fv,y=rv,name=if(l=="id")"Residual" else "Residuals",
                  marker=list(color="#145B66",size=7)) %>%
      layout(xaxis=list(title=if(l=="id")"Fitted Values" else "Fitted Values",tickfont=list(size=10)),
             yaxis=list(title=if(l=="id")"Residual" else "Residuals",tickfont=list(size=10)),
             showlegend=FALSE, margin=list(l=40,r=5,t=5,b=30),
             paper_bgcolor="transparent",plot_bgcolor="transparent") %>% config(displayModeBar=FALSE)
  })

  output$plt_qq <- renderPlotly({
    res <- reg_engine(); req(res$model)
    sr  <- sort(rstandard(res$model),na.last=NA)
    n   <- length(sr); tq <- qnorm((1:n-0.5)/n); l <- current_lang()
    plot_ly() %>%
      add_lines(x=c(-3,3),y=c(-3,3),name=if(l=="id")"Garis Normal" else "Normal Line",
                line=list(color="#C06436",dash="dash",width=1.5)) %>%
      add_markers(x=tq,y=sr,name=if(l=="id")"Kuantil Residual" else "Residual Quantiles",
                  marker=list(color="#68113F",size=7)) %>%
      layout(xaxis=list(title=if(l=="id")"Kuantil Teoretis" else "Theoretical Quantiles",tickfont=list(size=10)),
             yaxis=list(title=if(l=="id")"Residual Terstandar" else "Standardized Residuals",tickfont=list(size=10)),
             showlegend=FALSE, margin=list(l=40,r=5,t=5,b=30),
             paper_bgcolor="transparent",plot_bgcolor="transparent") %>% config(displayModeBar=FALSE)
  })

  output$plt_forest <- renderPlotly({
    res <- reg_engine(); req(res$coefs)
    cf  <- res$coefs; ci <- res$ci
    terms <- rownames(cf)[-1]; if(length(terms)==0) terms <- rownames(cf)
    est <- cf[-1,1]; low <- ci[-1,1]; high <- ci[-1,2]
    if (length(terms)!=length(est)) { est <- cf[,1]; low <- ci[,1]; high <- ci[,2] }
    term_lbl <- vapply(terms,var_label,character(1)); l <- current_lang()
    plot_ly() %>%
      add_lines(x=c(0,0),y=c(-0.5,length(terms)-0.5),name="Nol",
                line=list(color="#cbd5e1",dash="dash",width=1.5)) %>%
      add_trace(x=est,y=term_lbl,type="scatter",mode="markers",
                name=if(l=="id")"Koefisien" else "Coefficients",
                error_x=list(type="data",symmetric=FALSE,
                             array=high-est,arrayminus=est-low,
                             color="#8B0D37",width=4),
                marker=list(color="#F28C28",size=9,line=list(color="#8B0D37",width=1.5))) %>%
      layout(xaxis=list(title=if(l=="id")"Estimasi Koefisien (95% CI)" else "Coefficient Estimate (95% CI)",tickfont=list(size=10)),
             yaxis=list(title="",tickfont=list(size=11)),
             showlegend=FALSE, margin=list(l=130,r=10,t=5,b=30),
             paper_bgcolor="transparent",plot_bgcolor="transparent") %>% config(displayModeBar=FALSE)
  })

  # Diagnostic badges
  diag_badge <- function(css_cls, icon, label, detail) {
    div(class=paste("badge",css_cls), paste0(icon," ",label," ",detail))
  }
  output$ui_diag_vif <- renderUI({
    res <- reg_engine(); req(res)
    lbl <- t("diag_vif")
    div(class="diag-item",
        div(class="diag-title",lbl),
        if (length(res$x_cols)<=1) diag_badge("b-na","—",t("status_na"),"")
        else {
          mv <- max(res$vifs,na.rm=TRUE)
          if(mv<5)  diag_badge("b-ok",  "✓",t("status_ok"),  paste0("(Max VIF=",sprintf("%.2f",mv),")"))
          else if(mv<10) diag_badge("b-warn","⚠",t("status_warn"),paste0("(VIF=",sprintf("%.2f",mv),")"))
          else      diag_badge("b-fail","✗",t("status_fail"),paste0("(VIF=",sprintf("%.2f",mv),")"))
        })
  })
  output$ui_diag_bp <- renderUI({
    res <- reg_engine(); req(res); pv <- res$bp$p.value; lbl <- t("diag_bp")
    div(class="diag-item", div(class="diag-title",lbl),
        if(is.na(pv)) diag_badge("b-na","—","N/A","")
        else if(pv>=0.05) diag_badge("b-ok","✓",t("status_ok"),paste0("(p=",sprintf("%.3f",pv),")"))
        else diag_badge("b-fail","✗",t("status_fail"),paste0("(p=",sprintf("%.3f",pv),")")))
  })
  output$ui_diag_sw <- renderUI({
    res <- reg_engine(); req(res); pv <- res$sw$p.value; lbl <- t("diag_sw")
    div(class="diag-item", div(class="diag-title",lbl),
        if(is.na(pv)) diag_badge("b-na","—","N/A","")
        else if(pv>=0.05) diag_badge("b-ok","✓",t("status_ok"),paste0("(p=",sprintf("%.3f",pv),")"))
        else diag_badge("b-warn","⚠",t("status_warn"),paste0("(p=",sprintf("%.3f",pv),")")))
  })
  output$ui_diag_dw <- renderUI({
    res <- reg_engine(); req(res); dw <- res$dw$statistic; lbl <- t("diag_dw")
    div(class="diag-item", div(class="diag-title",lbl),
        if(is.na(dw)) diag_badge("b-na","—","N/A","")
        else if(dw>=1.5&&dw<=2.5) diag_badge("b-ok","✓",t("status_ok"),paste0("(DW=",sprintf("%.2f",dw),")"))
        else diag_badge("b-warn","⚠",t("status_warn"),paste0("(DW=",sprintf("%.2f",dw),")")))
  })

  output$ui_reg_narrative <- renderUI({
    res <- reg_engine(); req(res$coefs)
    cf <- res$coefs; l <- current_lang()
    b0 <- cf[1,1]; r2p <- round(res$r2*100,1); ar2p <- round(res$adj_r2*100,1)

    make_pred_items <- function() {
      lapply(2:nrow(cf), function(i) {
        vn <- rownames(cf)[i]; bv <- cf[i,1]; pv <- cf[i,4]
        arah <- if(l=="id") (if(bv>=0)"positif" else "negatif") else (if(bv>=0)"positive" else "negative")
        sig_s <- if(l=="id") (if(pv<0.05) "signifikan (p<0.05)" else "tidak signifikan (p≥0.05)")
                 else        (if(pv<0.05) "significant (p<0.05)" else "not significant (p≥0.05)")
        if (l=="id") tags$li(HTML(paste0(
          "<b>",var_label(vn)," (β = ",sprintf("%.4f",bv),"):</b> Hubungan <b>",arah,"</b>. ",
          "Setiap kenaikan 1 satuan ",var_label(vn)," berkaitan dengan perubahan <b>",sprintf("%.4f",abs(bv))," satuan</b> pada ",
          var_label(res$y_col)," (<i>ceteris paribus</i>). Variabel ini <b>",sig_s,"</b>.")))
        else tags$li(HTML(paste0(
          "<b>",var_label(vn)," (β = ",sprintf("%.4f",bv),"):</b> Shows a <b>",arah,"</b> relationship. ",
          "Each unit increase in ",var_label(vn)," is associated with a <b>",sprintf("%.4f",abs(bv))," unit change</b> in ",
          var_label(res$y_col)," (<i>ceteris paribus</i>). This predictor is <b>",sig_s,"</b>.")))
      })
    }

    if (l=="id") tagList(
      p(HTML(paste0("<b>1. Konstanta (Intercept):</b> Nilai konstanta sebesar <b>",sprintf("%.4f",b0),"</b> mencerminkan estimasi baseline variabel dependen (",var_label(res$y_col),") ketika semua prediktor bernilai nol."))),
      p(HTML("<b>2. Pengaruh Variabel Prediktor:</b>")),
      tags$ul(make_pred_items()),
      p(HTML(paste0("<b>3. Kebaikan Model (R²):</b> R² = <b>",sprintf("%.4f",res$r2)," (",r2p,"%)</b>, Adjusted R² = <b>",sprintf("%.4f",res$adj_r2)," (",ar2p,"%)</b>. Artinya, ",r2p,"% variasi dalam ",var_label(res$y_col)," dapat dijelaskan oleh model ini."))),
      p(HTML(paste0("<b>4. Uji Simultan (F-Test):</b> F-statistic = <b>",sprintf("%.2f",res$f_stat),"</b>, p-value = <b>",sprintf("%.4f",res$f_pval),"</b>. Secara bersama-sama, seluruh variabel independen berpengaruh signifikan terhadap variabel dependen."))),
      div(class="caveat-box",
          tags$b("Keterbatasan & Peringatan Ilmiah: "),
          "Analisis ini berbasis data observasional historis. Hasil regresi menunjukkan korelasi statistik empiris, bukan hubungan kausalitas yang dapat disimpulkan tanpa eksperimen terkontrol.")
    ) else tagList(
      p(HTML(paste0("<b>1. Intercept:</b> The intercept of <b>",sprintf("%.4f",b0),"</b> represents the baseline estimate of ",var_label(res$y_col)," when all predictor variables equal zero."))),
      p(HTML("<b>2. Predictor Effects:</b>")),
      tags$ul(make_pred_items()),
      p(HTML(paste0("<b>3. Goodness of Fit (R²):</b> R² = <b>",sprintf("%.4f",res$r2)," (",r2p,"%)</b>, Adjusted R² = <b>",sprintf("%.4f",res$adj_r2)," (",ar2p,"%)</b>. This means ",r2p,"% of variation in ",var_label(res$y_col)," is explained by the model."))),
      p(HTML(paste0("<b>4. Omnibus F-Test:</b> F-statistic = <b>",sprintf("%.2f",res$f_stat),"</b>, p-value = <b>",sprintf("%.4f",res$f_pval),"</b>. Jointly, all predictor variables exert a statistically significant effect on the dependent variable."))),
      div(class="caveat-box",
          tags$b("Methodological Caveat: "),
          "This analysis uses observational historical data. Regression estimates reflect empirical statistical associations, not causal relationships, without controlled experimentation.")
    )
  })

  # ===========================================================================
  # 7.3 CONCIERGE
  # ===========================================================================
  render_concierge <- function() {
    l <- current_lang()
    svc_colors <- c("#8B0D37","#F28C28","#C06436","#145B66","#68113F","#8B0D37","#F28C28","#C06436","#145B66")
    svcs <- list(
      list("conc_s1_title","conc_s1_desc"),list("conc_s2_title","conc_s2_desc"),
      list("conc_s3_title","conc_s3_desc"),list("conc_s4_title","conc_s4_desc"),
      list("conc_s5_title","conc_s5_desc"),list("conc_s6_title","conc_s6_desc"),
      list("conc_s7_title","conc_s7_desc"),list("conc_s8_title","conc_s8_desc"),
      list("conc_s9_title","conc_s9_desc")
    )
    flow_steps <- c("conc_s1_title","conc_s3_title","conc_s2_title","conc_s5_title","conc_s6_title","conc_s4_title","conc_s7_title")
    flow_colors <- c("#8B0D37","#F28C28","#C06436","#145B66","#68113F","#8B0D37","#C06436")

    tagList(
      # Service profile header
      div(class="card", style="margin-bottom:16px;",
          h2(style="font-size:16px;font-weight:800;color:#68113F;margin-bottom:4px;", t("conc_header")),
          p(style="font-size:12.5px;color:#7a6e78;margin:0 0 16px 0;", t("conc_sub")),

          # Service journey flow
          h3(style="font-size:12px;font-weight:800;color:#145B66;margin-bottom:10px;", t("conc_flow_title")),
          div(class="flow-track",
              do.call(tagList, lapply(seq_along(flow_steps), function(i) {
                tagList(
                  div(class="flow-step",
                      div(class="flow-num", style=paste0("background:",flow_colors[i],";"),
                          as.character(i)),
                      div(class="flow-label", gsub("^[0-9]+\\. ","",t(flow_steps[i])))),
                  if(i<length(flow_steps)) div(class="flow-arrow","→")
                )
              }))
          ),

          # 9 service cards
          h3(style="font-size:12px;font-weight:800;color:#68113F;margin-bottom:10px;", if(l=="id")"9 Layanan Utama" else "9 Core Services"),
          div(class="conc-services",
              lapply(seq_along(svcs), function(i) {
                div(class="service-card",
                    style=paste0("border-top:3px solid ",svc_colors[i],";"),
                    div(class="service-title", style=paste0("color:",svc_colors[i],";"), t(svcs[[i]][[1]])),
                    div(class="service-desc", t(svcs[[i]][[2]]))
                )
              })
          ),

          # Partnership note
          div(style="background:#fff9f0;border:1px solid #fed7aa;border-left:4px solid #F28C28;border-radius:8px;padding:12px 16px;font-size:12px;color:#92400e;",
              "⚠️ ", t("conc_note"))
      ),

      # Fleet spec
      div(class="card",
          h3(style="font-size:13px;font-weight:800;color:#68113F;margin-bottom:12px;", t("conc_fleet_title")),
          div(class="fleet-grid",
              div(class="fleet-item",div(class="fleet-icon","🚐"),div(class="fleet-text",t("conc_fleet_1"))),
              div(class="fleet-item",div(class="fleet-icon","💺"),div(class="fleet-text",t("conc_fleet_2"))),
              div(class="fleet-item",div(class="fleet-icon","🫁"),div(class="fleet-text",t("conc_fleet_3"))),
              div(class="fleet-item",div(class="fleet-icon","👨‍⚕️"),div(class="fleet-text",t("conc_fleet_4"))),
              div(class="fleet-item",div(class="fleet-icon","📡"),div(class="fleet-text",t("conc_fleet_5"))),
              div(class="fleet-item",div(class="fleet-icon","🧼"),div(class="fleet-text",t("conc_fleet_6")))
          )
      )
    )
  }

  # ===========================================================================
  # 7.4 BUSINESS OPPORTUNITIES
  # ===========================================================================
  render_business <- function() {
    l <- current_lang()
    cur_pat   <- isolate(input$biz_patients);  if(is.null(cur_pat))   cur_pat   <- 100
    cur_rate  <- isolate(input$biz_rate);      if(is.null(cur_rate))  cur_rate  <- 160
    cur_vcost <- isolate(input$biz_vcost);     if(is.null(cur_vcost)) cur_vcost <- 65
    cur_fcost <- isolate(input$biz_fcost);     if(is.null(cur_fcost)) cur_fcost <- 3500

    tagList(
      # Business profile
      div(class="card", style="margin-bottom:16px;",
          h2(style="font-size:16px;font-weight:800;color:#68113F;margin-bottom:4px;", t("biz_header")),
          p(style="font-size:12.5px;color:#7a6e78;margin:0 0 16px 0;", t("biz_sub")),

          div(class="biz-grid",
              div(class="biz-card",
                  div(class="biz-card-title","💡 ",t("biz_concept_title")),
                  div(class="biz-card-text",t("biz_concept_text"))),
              div(class="biz-card",
                  div(class="biz-card-title","🎯 ",t("biz_market_title")),
                  div(class="biz-card-text",t("biz_market_text"))),
              div(class="biz-card",
                  div(class="biz-card-title","🏥 ",t("biz_rs_title")),
                  div(class="biz-card-text",t("biz_rs_text"))),
              div(class="biz-card",
                  div(class="biz-card-title","🏨 ",t("biz_hotel_title")),
                  div(class="biz-card-text",t("biz_hotel_text")),
                  div(class="hotel-notice",style="margin-top:10px;padding:8px 10px;font-size:11px;",
                      "ℹ️ ",t("hotel_unavail")))
          ),

          div(class="biz-card",style="margin-top:14px;",
              div(class="biz-card-title","🚀 ",t("biz_value_title")),
              div(class="value-list",
                  lapply(paste0("biz_value_",1:5), function(k)
                    div(class="value-item",span(class="value-check","✓"),t(k)))
              )
          ),

          div(class="biz-card",style="margin-top:14px;",
              div(class="biz-card-title","🚑 ",t("biz_transport_title")),
              div(class="biz-card-text",t("biz_transport_text")))
      ),

      # Calculator
      div(class="card",
          h2(style="font-size:15px;font-weight:800;color:#145B66;margin-bottom:4px;", t("calc_title")),
          p(style="font-size:12px;color:#7a6e78;margin:0 0 14px 0;", t("calc_sub")),

          div(class="calc-inputs",
              div(tags$label(class="ctrl-label",t("calc_pat_lbl")),
                  numericInput("biz_patients",NULL,value=cur_pat,min=10,max=10000,step=10,width="100%")),
              div(tags$label(class="ctrl-label",t("calc_rate_lbl")),
                  numericInput("biz_rate",NULL,value=cur_rate,min=20,max=5000,step=10,width="100%")),
              div(tags$label(class="ctrl-label",t("calc_varcost_lbl")),
                  numericInput("biz_vcost",NULL,value=cur_vcost,min=5,max=1000,step=5,width="100%")),
              div(tags$label(class="ctrl-label",t("calc_fixed_lbl")),
                  numericInput("biz_fcost",NULL,value=cur_fcost,min=0,max=50000,step=500,width="100%"))
          ),

          uiOutput("ui_calc_metrics"),

          div(class="grid-2",style="margin-top:16px;",
              div(class="card",style="padding:12px;",
                  div(style="font-size:12px;font-weight:800;color:#334155;margin-bottom:8px;",t("calc_waterfall")),
                  plotlyOutput("plt_waterfall",height="230px")),
              div(class="card",style="padding:12px;",
                  div(style="font-size:12px;font-weight:800;color:#334155;margin-bottom:10px;",t("calc_scen_title")),
                  uiOutput("ui_scenarios"))
          ),
          div(class="disclaimer", t("calc_disclaimer"))
      )
    )
  }

  calc_data <- reactive({
    p <- input$biz_patients;  if(is.null(p)||is.na(p))  p  <- 100
    r <- input$biz_rate;      if(is.null(r)||is.na(r))  r  <- 160
    vc <- input$biz_vcost;    if(is.null(vc)||is.na(vc)) vc <- 65
    fc <- input$biz_fcost;    if(is.null(fc)||is.na(fc)) fc <- 3500
    rev  <- p * r; vcost <- p * vc; tcost <- vcost + fc
    prof  <- rev - tcost; margin <- if(rev>0) round(prof/rev*100,1) else 0
    list(p=p,r=r,rev=rev,vcost=vcost,fc=fc,tcost=tcost,prof=prof,margin=margin,annual=rev*12)
  })

  output$ui_calc_metrics <- renderUI({
    d <- calc_data(); l <- current_lang()
    fmt <- function(v) paste0("$",formatC(round(v),format="d",big.mark=","))
    div(class="calc-metrics",
        div(class="calc-metric", div(class="calc-metric-val",style="color:#8B0D37;",fmt(d$rev)),   div(class="calc-metric-lbl",t("calc_rev"))),
        div(class="calc-metric", div(class="calc-metric-val",style="color:#C06436;",fmt(d$tcost)), div(class="calc-metric-lbl",t("calc_cost"))),
        div(class="calc-metric", div(class="calc-metric-val",style="color:#145B66;",fmt(d$prof)),  div(class="calc-metric-lbl",t("calc_profit"))),
        div(class="calc-metric", div(class="calc-metric-val",style="color:#F28C28;",paste0(d$margin,"%")), div(class="calc-metric-lbl",t("calc_margin"))),
        div(class="calc-metric", div(class="calc-metric-val",style="color:#68113F;",fmt(d$annual)),div(class="calc-metric-lbl",t("calc_annual")))
    )
  })

  output$plt_waterfall <- renderPlotly({
    d <- calc_data(); l <- current_lang()
    cats <- if(l=="id") c("Pendapatan Kotor","Biaya Variabel","Biaya Tetap","Laba Bersih")
            else c("Gross Revenue","Variable Costs","Fixed Costs","Net Profit")
    vals <- c(d$rev,-d$vcost,-d$fc,d$prof)
    meas <- c("relative","relative","relative","total")
    plot_ly(type="waterfall",measure=meas,x=cats,y=vals,
            text=paste0("$",formatC(abs(round(vals)),format="d",big.mark=",")),
            textposition="outside",
            connector=list(line=list(color="#d1c4c0",width=1)),
            decreasing=list(marker=list(color="#C06436")),
            increasing=list(marker=list(color="#145B66")),
            totals=list(marker=list(color="#8B0D37"))) %>%
      layout(xaxis=list(title="",tickfont=list(size=10)),
             yaxis=list(title="USD ($)",tickfont=list(size=10)),
             margin=list(l=50,r=10,t=10,b=30),
             paper_bgcolor="transparent",plot_bgcolor="transparent") %>%
      config(displayModeBar=FALSE)
  })

  output$ui_scenarios <- renderUI({
    d <- calc_data(); l <- current_lang()
    scen <- function(pm,rm) {
      sp <- round(d$p*pm); sr <- d$r*rm
      prof <- sp*sr - (sp*65+3500)
      list(p=sp,profit=prof)
    }
    s1 <- scen(0.65,0.9); s2 <- scen(1.0,1.0); s3 <- scen(1.45,1.15)
    fmt <- function(v) paste0("$",formatC(round(v),format="d",big.mark=","))
    pmo <- if(l=="id") "pasien/bln" else "patients/mo"
    tagList(
      div(class="scen-card",style="background:#fff7ed;border-left:3px solid #F28C28;",
          div(class="scen-label",style="color:#c2410c;",t("calc_scen_low")),
          div(class="scen-val",fmt(s1$profit),if(l=="id")" / bln" else " / mo"),
          div(class="scen-sub",paste(s1$p,pmo))),
      div(class="scen-card",style="background:#f0fdf4;border-left:3px solid #16a34a;",
          div(class="scen-label",style="color:#15803d;",t("calc_scen_med")),
          div(class="scen-val",fmt(s2$profit),if(l=="id")" / bln" else " / mo"),
          div(class="scen-sub",paste(s2$p,pmo))),
      div(class="scen-card",style="background:#eff6ff;border-left:3px solid #3b82f6;",
          div(class="scen-label",style="color:#1d4ed8;",t("calc_scen_high")),
          div(class="scen-val",fmt(s3$profit),if(l=="id")" / bln" else " / mo"),
          div(class="scen-sub",paste(s3$p,pmo)))
    )
  })

  # ===========================================================================
  # 7.5 HOSPITALS
  # ===========================================================================
  render_hospitals <- function() {
    l <- current_lang()
    cur_c <- isolate(input$flt_country); if(is.null(cur_c)) cur_c <- "ALL"
    cur_j <- isolate(input$flt_jci);    if(is.null(cur_j)) cur_j <- "ALL"
    countries <- sort(unique(df_rs$negara))
    c_choices <- c(setNames("ALL",t("hosp_all")), setNames(countries,countries))
    j_choices <- c(setNames("ALL",t("hosp_all")),
                   setNames("JCI",t("hosp_jci_yes")),
                   setNames("NAT",t("hosp_jci_no")))
    tagList(
      div(class="card",
          div(style="display:grid;grid-template-columns:1fr 1fr;gap:14px;margin-bottom:14px;",
              selectInput("flt_country",t("hosp_filter_country"),choices=c_choices,selected=cur_c,width="100%"),
              selectInput("flt_jci",t("hosp_filter_jci"),choices=j_choices,selected=cur_j,width="100%")),
          DTOutput("tbl_hospitals"))
    )
  }

  output$tbl_hospitals <- renderDT({
    ds <- df_rs; l <- current_lang()
    if (!is.null(input$flt_country)&&input$flt_country!="ALL") ds <- ds[ds$negara==input$flt_country,]
    if (!is.null(input$flt_jci)&&input$flt_jci!="ALL") {
      if(input$flt_jci=="JCI") ds <- ds[ds$is_jci,] else ds <- ds[!ds$is_jci,]
    }
    acc_badge <- ifelse(ds$is_jci,
      '<span class="acc-jci">✓ JCI Accredited</span>',
      '<span class="acc-nat">National Standard</span>')
    nb <- paste0("<b>",ds$nama_rs,"</b>")
    state_col <- if("negara_bagian"%in%names(ds)) ds$negara_bagian else rep("-",nrow(ds))
    rdf <- data.frame(A=nb,B=ds$negara,C=state_col,D=ds$kota,E=acc_badge,
                      stringsAsFactors=FALSE,check.names=FALSE)
    names(rdf) <- c(t("hosp_col_name"),t("hosp_col_country"),t("hosp_col_state"),
                    t("hosp_col_city"),t("hosp_col_accred"))
    datatable(rdf,escape=FALSE,
              options=list(pageLength=15,lengthMenu=c(15,30,50,100),language=dt_lang()),
              rownames=FALSE)
  })

  # ===========================================================================
  # 7.6 TOURISM
  # ===========================================================================
  render_tourism <- function() {
    l <- current_lang()
    cur_cat <- isolate(input$flt_cat); if(is.null(cur_cat)) cur_cat <- "ALL"
    cats <- sort(unique(df_destinasi$kategori))
    cat_choices <- c(setNames("ALL",t("hosp_all")), setNames(cats,cats))
    tagList(
      div(class="card",
          div(style="max-width:300px;margin-bottom:14px;",
              selectInput("flt_cat",t("tour_filter_cat"),choices=cat_choices,selected=cur_cat,width="100%")),
          DTOutput("tbl_tourism"))
    )
  }

  output$tbl_tourism <- renderDT({
    ds <- df_destinasi
    if (!is.null(input$flt_cat)&&input$flt_cat!="ALL") ds <- ds[ds$kategori==input$flt_cat,]
    dest_badge <- paste0('<span class="dest-tag">',ds$kategori,'</span>')
    rdf <- data.frame(
      A=paste0("<b>",ds$nama_destinasi,"</b>"),B=ds$negara,C=ds$kota,D=dest_badge,
      stringsAsFactors=FALSE,check.names=FALSE)
    names(rdf) <- c(t("tour_col_dest"),t("tour_col_country"),t("tour_col_city"),t("tour_col_cat"))
    datatable(rdf,escape=FALSE,
              options=list(pageLength=15,lengthMenu=c(15,30,50),language=dt_lang()),
              rownames=FALSE)
  })

  # ===========================================================================
  # 7.7 PROCEDURES
  # ===========================================================================
  render_procedures <- function() {
    l <- current_lang()
    cur_sp <- isolate(input$flt_spec); if(is.null(cur_sp)) cur_sp <- "ALL"
    specs <- sort(unique(df_tindakan$bidang))
    spec_choices <- c(setNames("ALL",t("hosp_all")), setNames(specs,specs))
    tagList(
      div(class="card",
          div(style="max-width:300px;margin-bottom:14px;",
              selectInput("flt_spec",t("proc_filter_spec"),choices=spec_choices,selected=cur_sp,width="100%")),
          DTOutput("tbl_procedures"))
    )
  }

  output$tbl_procedures <- renderDT({
    ds <- df_tindakan
    if (!is.null(input$flt_spec)&&input$flt_spec!="ALL") ds <- ds[ds$bidang==input$flt_spec,]
    spec_badge <- paste0('<span class="spec-tag">',ds$bidang,'</span>')
    rdf <- data.frame(
      A=paste0("<b>",ds$tindakan_medis,"</b>"),B=spec_badge,C=ds$waktu_pemulihan,
      stringsAsFactors=FALSE,check.names=FALSE)
    names(rdf) <- c(t("proc_col_name"),t("proc_col_spec"),t("proc_col_recovery"))
    datatable(rdf,escape=FALSE,
              options=list(pageLength=15,lengthMenu=c(15,26),language=dt_lang()),
              rownames=FALSE)
  })

} # end server

# 8. LAUNCH -------------------------------------------------------------------
shinyApp(ui = ui, server = server)
