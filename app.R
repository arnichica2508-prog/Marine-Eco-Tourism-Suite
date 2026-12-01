# ==============================================================================
# DASHBOARD KELOMPOK 6 • Marine Eco-Tourism Analytics & Waste Mitigation
# Dibuat untuk: asmipds | Gaya: Professional Rose Pink, Bilingual (EN/ID)
# ==============================================================================

# Pemanggilan paket (explicit libraries untuk shinyapps.io)
library(shiny)
library(shinydashboard)
library(DT)
library(plotly)
library(ggplot2)
library(dplyr)

# ==============================================================================
# 1. DATA PREPROCESSING & CLEANING PIPELINE
# ==============================================================================

clean_num <- function(x) {
  val <- sub("^([0-9]+\\.[0-9]+).*", "\\1", as.character(x))
  as.numeric(val)
}

# 1.1 Ingestion Data Destinasi
if (file.exists("DataPDS.csv")) {
  data_destinasi <- read.csv("DataPDS.csv", sep = ";", stringsAsFactors = FALSE)
  data_destinasi$Wisatawan_Ribu_Jiwa <- clean_num(data_destinasi$Wisatawan_Ribu_Jiwa)
  data_destinasi$Volume_Sampah_Ton   <- clean_num(data_destinasi$Volume_Sampah_Ton)
  data_destinasi$Lama_Tinggal_Hari   <- clean_num(data_destinasi$Lama_Tinggal_Hari)
  data_destinasi$Jumlah_Hotel_Resto  <- as.numeric(data_destinasi$Jumlah_Hotel_Resto)
} else {
  data_destinasi <- data.frame(
    ID = 1:10,
    Nama_Destinasi = c("Gili Trawangan Lombok", "Kawasan Raja Ampat", "DAS Sungai Wisata Jawa", 
                       "Kawasan Pesisir Papua", "Destinasi Nasional Urban", "Resor Pesisir Tropis", 
                       "Kawasan Estuari Bahari", "Taman Wisata Terumbu Karang", "Pusat Wisata Alam Lestari", 
                       "Sentra Pelesir Pesisir"),
    Kategori_Wisata = c("Pulau Pesisir", "Bahari Konservasi", "Sungai Alam", "Wisata Bahari", 
                        "Kota Wisata", "Resor Pantai", "Pesisir Muara", "Taman Laut", 
                        "Warisan Alam", "Pantai Populer"),
    Wisatawan_Ribu_Jiwa = c(45.05, 18.02, 35.00, 22.04, 80.05, 62.00, 28.06, 38.04, 50.02, 72.08),
    Jumlah_Hotel_Resto = c(95, 30, 60, 35, 170, 115, 45, 70, 90, 140),
    Lama_Tinggal_Hari = c(3.05, 5.05, 1.08, 3.00, 2.05, 4.00, 2.00, 3.08, 3.02, 4.05),
    Volume_Sampah_Ton = c(78.04, 32.06, 54.02, 41.08, 142.00, 106.05, 48.02, 67.05, 88.06, 126.04),
    stringsAsFactors = FALSE
  )
}

# Tambahkan metrik rasio analitis
data_destinasi$Rasio_Sampah_Kg_Turis <- round((data_destinasi$Volume_Sampah_Ton * 1000) / (data_destinasi$Wisatawan_Ribu_Jiwa * 1000), 2)
data_destinasi$Status_Risiko <- ifelse(data_destinasi$Volume_Sampah_Ton >= 100, "Kritis",
                                ifelse(data_destinasi$Volume_Sampah_Ton >= 55, "Moderat", "Terkendali"))

# 1.2 Ingestion Data Literatur Riset
if (file.exists("RegresiPDS.csv")) {
  data_artikel <- read.delim("RegresiPDS.csv", sep = ";", stringsAsFactors = FALSE)
} else if (file.exists("RegresiPDS1.csv")) {
  raw_lines <- readLines("RegresiPDS1.csv", warn = FALSE)
  raw_lines <- raw_lines[raw_lines != "" & !grepl("^;+$", raw_lines)]
  data_artikel <- read.delim(text = raw_lines, sep = ";", stringsAsFactors = FALSE)
} else {
  data_artikel <- data.frame(
    No = 1:10,
    Kategori = c(rep("Inggris", 5), rep("Indonesia", 5)),
    Penulis_Tahun = c("Lee et al. (Tourism Management)", "Wang & Zhang (J. Cleaner Production)", 
                      "Rahman et al. (Springer ESPR)", "Santos et al. (Ocean & Coastal Mgmt)", 
                      "Higgins & Muller (J. Sustainable Tourism)", "Antara News Papua (2024)", 
                      "KLHK & Kompas Lestari (2025)", "SIPSN KLHK & Katadata (2024)", 
                      "Mongabay Indonesia (2025)", "Antara News Mataram (2024)"),
    Judul_Artikel = c("Measuring Environmental Carrying Capacity of Coastal Tourism",
                      "Assessing Carbon Footprint and Solid Waste in Island Tourism",
                      "Impact of Tourism-Induced Marine Plastic Debris on Coastal Quality",
                      "Coastal Tourism Pressures and Coral Reef Degradation",
                      "Data-Driven Approaches to Managing Overtourism and Waste",
                      "Sampah Plastik Ancam Destinasi Wisata Bahari Timur Indonesia",
                      "Hanya 21,9 Persen Sungai di Indonesia Penuhi Baku Mutu",
                      "Timbulan Sampah Indonesia Capai 33,79 Juta Ton",
                      "Tekanan Pesisir dan Kerusakan Terumbu Karang Raja Ampat",
                      "Tingkat Produksi Sampah Destinasi Wisata Gili Trawangan"),
    Metode_Penelitian = c("Ecological Footprint & DEA Modeling", "Life Cycle Assessment & Panel Regression", 
                          "Density Transect Sampling & Lab Analysis", "GIS Geospatial Modeling & Visual Census", 
                          "Big Data Tracking & Multivariate Regression", "Pemantauan Sampah Laut Pesisir & Survei", 
                          "Indeks Kualitas Air (IKA) & Uji Lab Kimia", "Agregasi Data Neraca Pengelolaan Sampah", 
                          "Analisis Citra Satelit Spasial & Uji Karang", "Timbangan Neraca Sampah Harian & Logistik"),
    Sampel_N = c("n = 320 responden & 12 titik pantai", "n = 85 fasilitas resor dan hotel", 
                 "n = 24 stasiun pesisir wisata", "n = 50 zona penyelaman diving", 
                 "n = 10.000 log pergerakan turis", "n = 8 kawasan perairan KTI", 
                 "n = 111 sungai prioritas nasional", "n = 38 provinsi di Indonesia", 
                 "n = 4 pulau zona konservasi", "n = 15 ton sampah/hari (30 hari pantau)"),
    Lokasi_Sumber_Data = c("Destinasi Pesisir dan Pulau Wisata", "Kawasan Resor Pulau Tropis", 
                           "Ekosistem Pantai & Estuari Wisata", "Taman Wisata Perairan Laut", 
                           "Destinasi Warisan Alam & Bahari", "Kawasan Timur Indonesia (Papua & Maluku)", 
                           "Daerah Aliran Sungai Wisata Indonesia", "Destinasi Wisata & Perkotaan Nasional", 
                           "Kawasan Ekowisata Bahari Raja Ampat", "Pulau Wisata Gili Trawangan, Lombok"),
    stringsAsFactors = FALSE
  )
}

# Tambahan Metadata dan Narasi Sintesis Riset
data_artikel$Kategori_Label <- ifelse(grepl("indonesia", tolower(data_artikel$Kategori)), "Indonesia (Nasional)", "Inggris (Internasional)")
data_artikel$Kategori_Badge <- ifelse(grepl("indonesia", tolower(data_artikel$Kategori)), "badge-id", "badge-en")
data_artikel$Bendera <- ifelse(grepl("indonesia", tolower(data_artikel$Kategori)), "🇮🇩 Nasional", "🇬🇧 Internasional")

# Narasi Sintesis Implikasi Mitigasi per Artikel
intisar_list <- c(
  "Menghitung batas ambang beban daya dukung (Carrying Capacity) pantai terhadap kapasitas asimilasi sampah padat agar kelestarian ekosistem pesisir tidak terdegradasi.",
  "Mengidentifikasi resor dan fasilitas pariwisata pulau tropis sebagai kontributor utama jejak karbon dan timbulan sampah padat per kapita turis, merekomendasikan transisi energi sirkular.",
  "Menemukan korelasi signifikan antara intensitas pengunjung harian dengan akumulasi serpihan mikroplastik di pesisir dan zona estuari pasang-surut.",
  "Pemodelan spasial GIS membuktikan bahwa tekanan aktivitas wisata tanpa fasilitas pengolahan limbah memicu percepatan pemutihan dan kematian terumbu karang.",
  "Pemanfaatan big data mobilitas turis untuk memproyeksikan lonjakan beban limbah mingguan secara real-time dan mengoptimalkan rute logistik kebersihan pesisir.",
  "Dokumentasi empiris ancaman sampah plastik terapung di perairan KTI (Papua & Maluku) yang mengancam keanekaragaman hayati laut dan daya tarik wisata bahari.",
  "Hasil uji laboratorium kimia menunjukkan 78,1% sungai nasional berada di bawah baku mutu, menekankan perlunya pengendalian limbah dari daerah aliran sungai wisata hulu.",
  "Neraca nasional mencatat timbulan sampah 33,79 juta ton per tahun, menuntut standarisasi bank sampah terintegrasi dan sistem pelaporan ESG untuk resor wisata.",
  "Analisis citra satelit mendeteksi dampak langsung sedimentasi dan sampah anorganik terhadap zona inti konservasi laut di 4 pulau utama Raja Ampat.",
  "Audit neraca timbulan limbah 15 ton/hari di Gili Trawangan membuktikan urgensi fasilitas daur ulang mandiri bertenaga surya langsung di pulau terpencil."
)

if (length(intisar_list) >= nrow(data_artikel)) {
  data_artikel$Intisari_Implikasi <- intisar_list[1:nrow(data_artikel)]
} else {
  data_artikel$Intisari_Implikasi <- paste("Kajian ilmiah mendalam mengenai strategi mitigasi limbah dan keberlanjutan daya dukung lingkungan di", data_artikel$Lokasi_Sumber_Data)
}

intisar_list_en <- c(
  "Quantifies coastal carrying capacity thresholds against solid waste assimilation limits to prevent degradation of coastal ecosystems.",
  "Identifies tropical island resorts and tourism facilities as major contributors to carbon footprint and per-capita solid waste, recommending circular energy transitions.",
  "Finds a significant correlation between daily visitor intensity and microplastic accumulation along coastal shorelines and tidal estuaries.",
  "GIS spatial modeling demonstrates that tourism pressure without adequate waste treatment accelerates coral bleaching and reef mortality.",
  "Uses tourist mobility big data to forecast weekly waste surges in real time and optimize coastal sanitation logistics routes.",
  "Provides empirical documentation of floating marine plastic debris threatening biodiversity and eco-tourism appeal across Eastern Indonesia (Papua & Maluku).",
  "Chemical lab testing shows 78.1% of priority national rivers fall below water quality standards, underscoring upstream tourism watershed control.",
  "National waste balance records 33.79 million tons of waste annually, demanding standardized integrated waste banks and ESG reporting for resorts.",
  "Satellite imagery analysis detects direct impacts of sedimentation and inorganic debris on marine conservation core zones across 4 main islands of Raja Ampat.",
  "A daily waste balance audit of 15 tons/day in Gili Trawangan highlights the urgency of autonomous solar-powered recycling hubs on remote islands."
)

if (length(intisar_list_en) >= nrow(data_artikel)) {
  data_artikel$Intisari_Implikasi_EN <- intisar_list_en[1:nrow(data_artikel)]
} else {
  data_artikel$Intisari_Implikasi_EN <- paste("In-depth scientific study on waste mitigation strategies and environmental carrying capacity in", data_artikel$Lokasi_Sumber_Data)
}

format_risk_label <- function(status, lang = "en") {
  if (lang == "id") return(status)
  ifelse(status == "Kritis", "Critical",
  ifelse(status == "Moderat", "Moderate", "Controlled"))
}

# 1.3 Estimasi Model Regresi Linier OLS
fit_model <- lm(Wisatawan_Ribu_Jiwa ~ Volume_Sampah_Ton, data = data_destinasi)

# ==============================================================================
# 2. USER INTERFACE (UI)
# ==============================================================================

ui <- dashboardPage(
  skin = "blue",
  
  # --- Header Dashboard ---
  dashboardHeader(
    title = tags$span(
      style = "font-weight: 800; font-size: 16px; letter-spacing: 0.7px;",
      "DASHBOARD KELOMPOK 6"
    ),
    titleWidth = 300,
    tags$li(
      class = "dropdown navbar-problem-wrap",
      tags$div(
        class = "navbar-problem-inner",
        tags$span(
          id = "navbar_problem_title",
          class = "navbar-problem-text",
          "Tourism Waste Generation & Environmental Carrying Capacity Analysis"
        ),
        tags$span(
          id = "navbar_problem_sub",
          class = "navbar-problem-sub",
          "Impact of Visitor Intensity on Waste Volume Across Coastal, River, Nature & Urban Destinations"
        )
      )
    )
  ),
  
  # --- Sidebar Navigasi ---
  dashboardSidebar(
    width = 300,
    sidebarMenu(
      id = "side_tabs",
      menuItem("Destinations & Marine Data", tabName = "tab_data", icon = icon("umbrella-beach")),
      menuItem("Visualizations & Charts", tabName = "tab_grafik", icon = icon("chart-pie")),
      menuItem("Regression & Simulator", tabName = "tab_regresi", icon = icon("calculator")),
      menuItem("Literature & Articles", tabName = "tab_artikel", icon = icon("book-open"),
               badgeLabel = "10 Studies", badgeColor = "maroon"),
      menuItem("Green Business", tabName = "tab_bisnis", icon = icon("seedling"))
    ),
    hr(style = "border-color: #F3DCE7; margin: 16px 20px;"),
    uiOutput("sidebar_project_card_ui")
  ),
  
  # --- Konten Halaman (Body) ---
  dashboardBody(
    tags$head(
      tags$style(HTML("
        @import url('https://fonts.googleapis.com/css2?family=Inter:wght@400;500;600;700&family=JetBrains+Mono:wght@500;600;700&family=Plus+Jakarta+Sans:wght@500;600;700;800&display=swap');
        
        body, .main-header .logo, .content-wrapper, .right-side,
        .main-sidebar, .sidebar-menu > li > a,
        h1, h2, h3, h4, h5, h6, p, label, input, select, textarea, button,
        .box-title, .btn, table, .dataTables_wrapper {
          font-family: 'Plus Jakarta Sans', 'Inter', -apple-system, BlinkMacSystemFont, sans-serif;
        }
        
        body {
          color: #1F1219;
          background-color: #FDF7FA;
          -webkit-font-smoothing: antialiased;
        }
        
        .content-wrapper, .right-side {
          background-color: #FDF7FA !important;
          padding: 18px 20px 32px !important;
        }
        
        /* Header & Navbar Executive Rose Pink */
        .skin-blue .main-header .navbar {
          background: linear-gradient(90deg, #831843 0%, #9D174D 55%, #BE185D 100%) !important;
          box-shadow: 0 3px 14px rgba(131, 24, 67, 0.22);
          border-bottom: 1px solid rgba(255, 255, 255, 0.1);
          display: flex !important;
          align-items: center;
          flex-wrap: nowrap;
        }
        .skin-blue .main-header .navbar::before,
        .skin-blue .main-header .navbar::after {
          display: none !important;
        }
        .skin-blue .main-header .logo {
          background: #6B1239 !important;
          color: #FFF1F7 !important;
          border-right: 1px solid rgba(255, 255, 255, 0.12);
          border-bottom: 1px solid rgba(255, 255, 255, 0.12);
          transition: background 0.2s ease;
        }
        .skin-blue .main-header .logo:hover {
          background: #580E2E !important;
        }
        .skin-blue .main-header .navbar .sidebar-toggle {
          color: #FCE7F3 !important;
          float: none !important;
          flex-shrink: 0;
          transition: all 0.2s ease;
        }
        .skin-blue .main-header .navbar .sidebar-toggle:hover {
          background-color: rgba(255, 255, 255, 0.12) !important;
          color: #FFFFFF !important;
        }
        .skin-blue .main-header .navbar .navbar-custom-menu {
          float: none !important;
          flex: 1;
          min-width: 0;
          display: flex;
          align-items: center;
        }
        .skin-blue .main-header .navbar .navbar-custom-menu > .nav {
          width: 100%;
          display: flex;
          align-items: center;
          margin: 0;
        }
        .navbar-problem-wrap {
          flex: 1;
          min-width: 0;
          padding: 0 18px 0 8px;
        }
        .navbar-problem-inner {
          display: flex;
          flex-direction: column;
          justify-content: center;
          line-height: 1.22;
          padding: 5px 0;
        }
        .navbar-problem-text {
          color: #FFFFFF;
          font-size: 14.5px;
          font-weight: 700;
          letter-spacing: 0.2px;
          white-space: nowrap;
          overflow: hidden;
          text-overflow: ellipsis;
        }
        .navbar-problem-sub {
          color: #FCE7F3;
          font-size: 11.5px;
          font-weight: 500;
          opacity: 0.92;
          white-space: nowrap;
          overflow: hidden;
          text-overflow: ellipsis;
        }
        @media (max-width: 767px) {
          .navbar-problem-sub { display: none; }
          .navbar-problem-text { font-size: 13px; }
        }
        
        /* Sidebar Clean Rose Slate */
        .skin-blue .main-sidebar {
          background-color: #FFFFFF !important;
          border-right: 1px solid #F3DCE7;
          box-shadow: 2px 0 12px rgba(131, 24, 67, 0.04);
        }
        .skin-blue .sidebar-menu > li {
          margin: 4px 12px;
        }
        .skin-blue .sidebar-menu > li > a {
          color: #523A46 !important;
          font-weight: 600;
          font-size: 13.5px;
          border-radius: 10px;
          padding: 11px 14px;
          border-left: 3px solid transparent !important;
          transition: all 0.2s ease;
        }
        .skin-blue .sidebar-menu > li > a > .fa,
        .skin-blue .sidebar-menu > li > a > .fas,
        .skin-blue .sidebar-menu > li > a > .far {
          width: 20px;
          margin-right: 8px;
          color: #9D6B82;
          transition: color 0.2s ease;
        }
        .skin-blue .sidebar-menu > li:hover > a {
          color: #831843 !important;
          background-color: #FDF2F8 !important;
          border-left: 3px solid #F472B6 !important;
        }
        .skin-blue .sidebar-menu > li.active > a {
          color: #9D174D !important;
          background: linear-gradient(90deg, #FCE7F3 0%, #FDF2F8 100%) !important;
          font-weight: 700;
          border-left: 3px solid #BE185D !important;
          box-shadow: 0 2px 8px rgba(190, 24, 93, 0.1);
        }
        .skin-blue .sidebar-menu > li.active > a > .fa,
        .skin-blue .sidebar-menu > li.active > a > .fas {
          color: #BE185D !important;
        }
        .sidebar-menu .badge.bg-maroon {
          background-color: #FCE7F3 !important;
          color: #9D174D !important;
          border: 1px solid #FBCFE8;
          font-weight: 700;
          font-size: 10px;
          border-radius: 6px;
          padding: 3px 7px;
        }
        
        /* Top Navigation Bar + Language Switcher */
        .top-nav-bar {
          background: #FFFFFF;
          border-radius: 14px;
          padding: 10px 16px;
          margin-bottom: 20px;
          border: 1px solid #F3DCE7;
          box-shadow: 0 1px 4px rgba(131, 24, 67, 0.04);
          display: flex;
          flex-wrap: wrap;
          align-items: center;
          gap: 8px;
        }
        .top-nav-title {
          font-size: 12px;
          font-weight: 700;
          color: #831843;
          text-transform: uppercase;
          letter-spacing: 0.6px;
          margin-right: 4px;
          display: flex;
          align-items: center;
          gap: 6px;
        }
        .btn-nav-pill {
          background: #FDF8FA !important;
          color: #523A46 !important;
          font-weight: 600 !important;
          font-size: 12.5px !important;
          border-radius: 8px !important;
          border: 1px solid #F3DCE7 !important;
          padding: 7px 13px !important;
          transition: all 0.2s ease !important;
          box-shadow: none !important;
        }
        .btn-nav-pill:hover {
          background: #9D174D !important;
          color: #FFFFFF !important;
          border-color: #9D174D !important;
          transform: translateY(-1px);
          box-shadow: 0 4px 10px rgba(157, 23, 77, 0.22) !important;
        }
        .btn-nav-pill.active {
          background: linear-gradient(135deg, #BE185D 0%, #831843 100%) !important;
          color: #FFFFFF !important;
          border-color: #BE185D !important;
          box-shadow: 0 3px 10px rgba(190, 24, 93, 0.25) !important;
        }
        .btn-nav-pill.active:hover {
          background: linear-gradient(135deg, #DB2777 0%, #9D174D 100%) !important;
        }
        
        /* Language Toggle Segment */
        .lang-switch-wrap {
          margin-left: auto;
          display: flex;
          align-items: center;
          gap: 8px;
          background: #FDF2F8;
          border: 1px solid #FBCFE8;
          border-radius: 10px;
          padding: 4px 6px 4px 10px;
        }
        .lang-switch-label {
          font-size: 11.5px;
          font-weight: 700;
          color: #831843;
          letter-spacing: 0.3px;
        }
        .lang-switch-wrap .form-group {
          margin-bottom: 0 !important;
        }
        .lang-switch-wrap .shiny-options-group {
          display: flex;
          gap: 4px;
        }
        .lang-switch-wrap .radio-inline {
          margin: 0 !important;
          padding: 0 !important;
        }
        .lang-switch-wrap input[type='radio'] {
          display: none;
        }
        .lang-switch-wrap input[type='radio'] + span {
          display: inline-block;
          background: transparent;
          color: #831843;
          font-weight: 700;
          font-size: 11.5px;
          padding: 4px 10px;
          border-radius: 7px;
          cursor: pointer;
          transition: all 0.18s ease;
        }
        .lang-switch-wrap input[type='radio']:checked + span {
          background: #BE185D;
          color: #FFFFFF;
          box-shadow: 0 2px 6px rgba(190, 24, 93, 0.28);
        }
        
        /* Hero Problem Statement Banner */
        .hero-problem-card {
          background: linear-gradient(135deg, #FFFFFF 0%, #FDF2F8 65%, #FCE7F3 100%);
          border: 1px solid #FBCFE8;
          border-left: 4px solid #BE185D;
          border-radius: 14px;
          padding: 20px 24px;
          margin-bottom: 22px;
          box-shadow: 0 2px 12px rgba(131, 24, 67, 0.05);
        }
        .hero-problem-eyebrow {
          display: inline-block;
          font-size: 10.5px;
          font-weight: 700;
          text-transform: uppercase;
          letter-spacing: 0.7px;
          color: #9D174D;
          background: #FCE7F3;
          border: 1px solid #FBCFE8;
          padding: 3px 10px;
          border-radius: 6px;
          margin-bottom: 8px;
        }
        .hero-problem-title {
          font-size: 18px;
          font-weight: 800;
          color: #500724;
          margin: 0 0 6px;
          letter-spacing: -0.2px;
        }
        .hero-problem-desc {
          font-size: 13.5px;
          color: #47323C;
          line-height: 1.6;
          margin: 0 0 12px;
        }
        .hero-problem-tags {
          display: flex;
          flex-wrap: wrap;
          gap: 8px;
        }
        .hero-tag-pill {
          background: #FFFFFF;
          color: #831843;
          border: 1px solid #FBCFE8;
          font-size: 11.5px;
          font-weight: 600;
          padding: 4px 10px;
          border-radius: 6px;
        }
        
        /* Cards & Box */
        .box {
          border-radius: 14px !important;
          border: 1px solid #F3DCE7 !important;
          border-top: 3px solid #BE185D !important;
          box-shadow: 0 1px 3px rgba(131, 24, 67, 0.04), 0 6px 18px rgba(131, 24, 67, 0.03) !important;
          background: #FFFFFF !important;
          margin-bottom: 22px;
          overflow: hidden;
        }
        .box.box-primary { border-top-color: #831843 !important; }
        .box.box-info    { border-top-color: #BE185D !important; }
        .box.box-success { border-top-color: #DB2777 !important; }
        .box.box-warning { border-top-color: #9D174D !important; }
        
        .box-header {
          border-bottom: 1px solid #FDF2F8;
          padding: 16px 22px;
          background-color: #FFFFFF;
        }
        .box-header .box-title {
          font-weight: 700;
          font-size: 15.5px;
          color: #500724;
          letter-spacing: -0.1px;
        }
        .box-body {
          padding: 20px 22px;
        }
        
        /* Executive KPI Cards */
        .exec-kpi-card {
          background: #FFFFFF;
          border-radius: 14px;
          padding: 20px 22px;
          margin-bottom: 22px;
          border: 1px solid #F3DCE7;
          border-top: 3px solid #BE185D;
          position: relative;
          display: flex;
          align-items: center;
          justify-content: space-between;
          gap: 12px;
          transition: all 0.22s ease;
          box-shadow: 0 1px 3px rgba(131, 24, 67, 0.04), 0 4px 12px rgba(131, 24, 67, 0.03);
        }
        .exec-kpi-card:hover {
          transform: translateY(-2px);
          box-shadow: 0 8px 22px rgba(190, 24, 93, 0.1);
          border-color: #FBCFE8;
        }
        .kpi-berry  { border-top-color: #831843; }
        .kpi-rose   { border-top-color: #BE185D; }
        .kpi-pink   { border-top-color: #DB2777; }
        .kpi-mauve  { border-top-color: #9D174D; }
        .kpi-plum   { border-top-color: #A21CAF; }
        
        .exec-kpi-val {
          font-size: 27px;
          font-weight: 800;
          line-height: 1.15;
          color: #500724;
          font-variant-numeric: tabular-nums;
          margin-bottom: 4px;
          letter-spacing: -0.4px;
        }
        .exec-kpi-title {
          font-size: 11.5px;
          font-weight: 700;
          color: #7D5A6A;
          text-transform: uppercase;
          letter-spacing: 0.6px;
        }
        .exec-kpi-icon {
          width: 46px;
          height: 46px;
          border-radius: 12px;
          display: flex;
          align-items: center;
          justify-content: center;
          font-size: 20px;
          flex-shrink: 0;
        }
        .kpi-berry .exec-kpi-icon { background: #FCE7F3; color: #831843; }
        .kpi-rose  .exec-kpi-icon { background: #FDF2F8; color: #BE185D; border: 1px solid #FBCFE8; }
        .kpi-pink  .exec-kpi-icon { background: #FCE7F3; color: #DB2777; }
        .kpi-mauve .exec-kpi-icon { background: #FFF1F2; color: #9D174D; border: 1px solid #FECDD3; }
        .kpi-plum  .exec-kpi-icon { background: #FAE8FF; color: #A21CAF; }
        
        /* Form Inputs & Focus States */
        .form-control, .selectize-input {
          border-radius: 9px !important;
          border: 1px solid #E5C7D6 !important;
          box-shadow: none !important;
          font-size: 13px !important;
          color: #1F1219 !important;
          transition: border-color 0.2s ease, box-shadow 0.2s ease !important;
        }
        .form-control:focus, .selectize-input.focus {
          border-color: #BE185D !important;
          box-shadow: 0 0 0 3px rgba(190, 24, 93, 0.12) !important;
        }
        
        /* Category Quick Filter Segment */
        .category-filter-container {
          background: #FDF8FA;
          border-radius: 12px;
          padding: 14px 16px;
          margin-bottom: 18px;
          border: 1px solid #F3DCE7;
        }
        .category-filter-container .shiny-options-group {
          display: flex;
          flex-wrap: wrap;
          gap: 8px;
        }
        .category-filter-container .radio-inline {
          margin: 0 !important;
          padding: 0 !important;
        }
        .category-filter-container input[type='radio'] {
          display: none;
        }
        .category-filter-container input[type='radio'] + span {
          display: inline-block;
          background: #FFFFFF;
          color: #523A46;
          font-weight: 600;
          font-size: 12.5px;
          padding: 6px 14px;
          border-radius: 8px;
          border: 1px solid #E5C7D6;
          cursor: pointer;
          transition: all 0.18s ease;
        }
        .category-filter-container input[type='radio'] + span:hover {
          border-color: #BE185D;
          color: #BE185D;
        }
        .category-filter-container input[type='radio']:checked + span {
          background: #831843;
          color: #FFFFFF;
          border-color: #831843;
          box-shadow: 0 2px 8px rgba(131, 24, 67, 0.24);
        }
        
        /* Mode Radio Inline for Data View */
        .radio-inline {
          font-weight: 600;
          color: #523A46;
          font-size: 13px;
        }
        
        /* Control Panel for Article Separation Options */
        .article-control-panel {
          background: #FFFFFF;
          border-radius: 14px;
          border: 1px solid #F3DCE7;
          border-top: 3px solid #831843;
          padding: 20px 24px;
          margin-bottom: 22px;
          box-shadow: 0 1px 3px rgba(131, 24, 67, 0.04), 0 6px 18px rgba(131, 24, 67, 0.03);
        }
        .article-control-header {
          display: flex;
          align-items: center;
          justify-content: space-between;
          flex-wrap: wrap;
          gap: 12px;
          border-bottom: 1px solid #F3DCE7;
          padding-bottom: 14px;
          margin-bottom: 16px;
        }
        
        /* Article Separation Options Pills */
        .article-pill-group .shiny-options-group {
          display: flex;
          flex-wrap: wrap;
          gap: 8px;
        }
        .article-pill-group .radio-inline {
          margin: 0 !important;
          padding: 0 !important;
        }
        .article-pill-group input[type='radio'] {
          display: none;
        }
        .article-pill-group input[type='radio'] + span {
          display: inline-block;
          background: #FDF8FA;
          color: #523A46;
          font-weight: 600;
          font-size: 12.5px;
          padding: 7px 14px;
          border-radius: 8px;
          border: 1px solid #E5C7D6;
          cursor: pointer;
          transition: all 0.18s ease;
        }
        .article-pill-group input[type='radio'] + span:hover {
          border-color: #BE185D;
          color: #BE185D;
        }
        .article-pill-group input[type='radio']:checked + span {
          background: linear-gradient(135deg, #BE185D 0%, #9D174D 100%);
          color: #FFFFFF;
          border-color: #BE185D;
          box-shadow: 0 2px 8px rgba(190, 24, 93, 0.25);
        }
        
        /* TabBox Custom Styling */
        .nav-tabs-custom {
          border-radius: 14px !important;
          box-shadow: 0 1px 3px rgba(131, 24, 67, 0.04), 0 6px 18px rgba(131, 24, 67, 0.03) !important;
          border: 1px solid #F3DCE7 !important;
          background: #FFFFFF !important;
          overflow: hidden;
          margin-bottom: 24px;
        }
        .nav-tabs-custom > .nav-tabs {
          border-bottom: 1px solid #F3DCE7 !important;
          background-color: #FDF8FA !important;
          padding: 8px 16px 0 !important;
        }
        .nav-tabs-custom > .nav-tabs > li {
          margin-right: 6px !important;
        }
        .nav-tabs-custom > .nav-tabs > li > a {
          border-radius: 8px 8px 0 0 !important;
          font-weight: 600 !important;
          font-size: 13px !important;
          color: #7D5A6A !important;
          border: none !important;
          padding: 10px 18px !important;
          transition: all 0.18s ease !important;
        }
        .nav-tabs-custom > .nav-tabs > li.active {
          border-top-color: transparent !important;
        }
        .nav-tabs-custom > .nav-tabs > li.active > a {
          color: #BE185D !important;
          background: #FFFFFF !important;
          font-weight: 700 !important;
          border-bottom: 2.5px solid #BE185D !important;
        }
        
        /* Destination Interactive Cards */
        .dest-card {
          background: #FFFFFF;
          border: 1px solid #F3DCE7;
          border-radius: 12px;
          padding: 18px;
          margin-bottom: 16px;
          cursor: pointer;
          transition: all 0.2s ease;
          position: relative;
        }
        .dest-card:hover {
          border-color: #DB2777;
          transform: translateY(-2px);
          box-shadow: 0 8px 20px rgba(190, 24, 93, 0.09);
        }
        .dest-card.selected {
          border: 1.5px solid #BE185D;
          background: #FDF2F8;
          box-shadow: 0 6px 18px rgba(190, 24, 93, 0.14);
        }
        .dest-card-title {
          font-weight: 700;
          font-size: 14.5px;
          color: #500724;
          margin-bottom: 3px;
        }
        .dest-card-meta {
          font-size: 12px;
          color: #7D5A6A;
          font-weight: 500;
          margin-bottom: 12px;
        }
        .dest-card-stat {
          display: flex;
          justify-content: space-between;
          font-size: 12px;
          color: #523A46;
          padding: 5px 0;
          border-top: 1px solid #FDF2F8;
          font-variant-numeric: tabular-nums;
        }
        .dest-card-stat strong {
          color: #500724;
        }
        .dest-card-btn {
          margin-top: 12px;
          width: 100%;
          border-radius: 8px;
          background: #FDF8FA;
          border: 1px solid #E5C7D6;
          color: #500724;
          font-weight: 600;
          font-size: 12px;
          padding: 7px 10px;
          text-align: center;
          transition: all 0.18s ease;
        }
        .dest-card:hover .dest-card-btn,
        .dest-card.selected .dest-card-btn {
          background: #BE185D;
          color: #FFFFFF;
          border-color: #BE185D;
        }
        
        /* Article Cards */
        .article-card {
          background: #FFFFFF;
          border: 1px solid #F3DCE7;
          border-radius: 12px;
          padding: 20px;
          margin-bottom: 18px;
          transition: all 0.2s ease;
          display: flex;
          flex-direction: column;
          justify-content: space-between;
          min-height: 290px;
          box-shadow: 0 1px 3px rgba(131, 24, 67, 0.03);
        }
        .article-card:hover {
          border-color: #DB2777;
          transform: translateY(-2px);
          box-shadow: 0 8px 20px rgba(190, 24, 93, 0.09);
        }
        .article-card.selected {
          border: 1.5px solid #BE185D;
          background: #FDF2F8;
          box-shadow: 0 6px 18px rgba(190, 24, 93, 0.14);
        }
        .article-card-title {
          font-weight: 700;
          font-size: 14.5px;
          color: #500724;
          line-height: 1.4;
          margin-bottom: 8px;
        }
        .article-card-author {
          font-size: 12px;
          font-weight: 600;
          color: #7D5A6A;
          margin-bottom: 10px;
        }
        .article-card-method {
          font-size: 11.5px;
          color: #523A46;
          background: #FDF8FA;
          border: 1px solid #F3DCE7;
          border-radius: 8px;
          padding: 8px 10px;
          margin-bottom: 8px;
        }
        
        /* Spotlight Panels */
        .spotlight-box {
          background: #FFFFFF;
          border: 1px solid #FBCFE8;
          border-left: 4px solid #BE185D;
          border-radius: 14px;
          padding: 22px 24px;
          margin-bottom: 24px;
          box-shadow: 0 4px 16px rgba(131, 24, 67, 0.06);
        }
        .spotlight-header {
          display: flex;
          align-items: center;
          justify-content: space-between;
          flex-wrap: wrap;
          gap: 10px;
          border-bottom: 1px solid #FCE7F3;
          padding-bottom: 14px;
          margin-bottom: 16px;
        }
        .spotlight-metric-box {
          background: #FDF8FA;
          border-radius: 10px;
          padding: 14px;
          border: 1px solid #F3DCE7;
          text-align: center;
          font-variant-numeric: tabular-nums;
        }
        
        .article-spotlight-box {
          background: #FFFFFF;
          border: 1px solid #FBCFE8;
          border-left: 4px solid #831843;
          border-radius: 14px;
          padding: 22px 24px;
          margin-bottom: 24px;
          box-shadow: 0 4px 16px rgba(131, 24, 67, 0.06);
        }
        .article-spotlight-header {
          display: flex;
          align-items: center;
          justify-content: space-between;
          flex-wrap: wrap;
          gap: 10px;
          border-bottom: 1px solid #FCE7F3;
          padding-bottom: 14px;
          margin-bottom: 16px;
        }
        
        /* Semantic Status Badges */
        .badge-kritis { background-color: #FEF2F2; color: #B91C1C; border: 1px solid #FECACA; padding: 4px 10px; border-radius: 6px; font-weight: 700; font-size: 11px; letter-spacing: 0.2px; }
        .badge-moderat { background-color: #FFFBEB; color: #B45309; border: 1px solid #FDE68A; padding: 4px 10px; border-radius: 6px; font-weight: 700; font-size: 11px; letter-spacing: 0.2px; }
        .badge-terkendali { background-color: #ECFDF5; color: #047857; border: 1px solid #A7F3D0; padding: 4px 10px; border-radius: 6px; font-weight: 700; font-size: 11px; letter-spacing: 0.2px; }
        
        .badge-id { background: #FFF1F2; color: #BE123C; border: 1px solid #FECDD3; padding: 3px 10px; border-radius: 6px; font-weight: 700; font-size: 11px; }
        .badge-en { background: #FDF2F8; color: #831843; border: 1px solid #FBCFE8; padding: 3px 10px; border-radius: 6px; font-weight: 700; font-size: 11px; }
        
        /* Quick Presets Buttons */
        .btn-preset {
          background: #FDF8FA !important;
          border: 1px solid #E5C7D6 !important;
          color: #500724 !important;
          font-weight: 600 !important;
          border-radius: 8px !important;
          font-size: 12px !important;
          padding: 6px 12px !important;
          margin-right: 6px !important;
          margin-bottom: 8px !important;
          transition: all 0.18s ease !important;
        }
        .btn-preset:hover {
          background: #BE185D !important;
          color: #FFFFFF !important;
          border-color: #BE185D !important;
        }
        
        /* Regression Prediction Card */
        .exec-pred-card {
          background: linear-gradient(145deg, #FFFFFF 0%, #FDF2F8 100%);
          border-radius: 12px;
          padding: 22px;
          text-align: center;
          border: 1px solid #FBCFE8;
          margin-top: 14px;
        }
        
        /* Slider Input Theme (Executive Rose Pink) */
        .irs--shiny .irs-bar {
          background: #BE185D !important;
          border-top: 1px solid #BE185D !important;
          border-bottom: 1px solid #BE185D !important;
        }
        .irs--shiny .irs-from, .irs--shiny .irs-to, .irs--shiny .irs-single {
          background-color: #831843 !important;
          font-weight: 600;
        }
        .irs--shiny .irs-handle {
          border: 2px solid #BE185D !important;
          background-color: #FFFFFF !important;
          box-shadow: 0 2px 6px rgba(190, 24, 93, 0.28);
        }
        
        /* Regression Summary Output */
        #summary_model_text {
          font-family: 'JetBrains Mono', monospace !important;
          font-size: 12px;
          background-color: #2A0A18;
          color: #FDF2F8;
          border: 1px solid #500724;
          border-radius: 10px;
          padding: 14px 16px;
          line-height: 1.55;
        }
        
        /* Green Business Model Boxes */
        .exec-biz-box {
          background: #FFFFFF;
          border-radius: 14px;
          padding: 22px 24px;
          border: 1px solid #F3DCE7;
          border-top: 3px solid #BE185D;
          margin-bottom: 22px;
          box-shadow: 0 1px 3px rgba(131, 24, 67, 0.04), 0 6px 18px rgba(131, 24, 67, 0.03);
          transition: all 0.22s ease;
        }
        .exec-biz-box:hover {
          transform: translateY(-2px);
          border-color: #FBCFE8;
          box-shadow: 0 10px 26px rgba(190, 24, 93, 0.1);
        }
        .exec-biz-box h4 {
          font-weight: 700;
          color: #500724;
          margin-top: 12px;
          margin-bottom: 12px;
          font-size: 16px;
        }
        .exec-biz-box p {
          color: #523A46;
          font-size: 13.5px;
          line-height: 1.55;
          margin-bottom: 8px;
        }
        
        /* Side by Side Comparison Layout */
        .comparison-col-id {
          background: #FFFFFF;
          border: 1px solid #F3DCE7;
          border-top: 3px solid #E11D48;
          border-radius: 14px;
          padding: 20px;
          margin-bottom: 20px;
          box-shadow: 0 2px 10px rgba(131, 24, 67, 0.03);
        }
        .comparison-col-en {
          background: #FFFFFF;
          border: 1px solid #F3DCE7;
          border-top: 3px solid #9D174D;
          border-radius: 14px;
          padding: 20px;
          margin-bottom: 20px;
          box-shadow: 0 2px 10px rgba(131, 24, 67, 0.03);
        }
        
        /* DataTables Professional Styling */
        table.dataTable thead th {
          background-color: #FDF2F8 !important;
          color: #831843 !important;
          font-weight: 700 !important;
          font-size: 11.5px !important;
          text-transform: uppercase;
          letter-spacing: 0.4px;
          border-bottom: 2px solid #FBCFE8 !important;
          padding: 12px 10px !important;
        }
        table.dataTable tbody td {
          font-size: 13px;
          color: #1F1219;
          padding: 10px !important;
          border-bottom: 1px solid #FDF2F8 !important;
          font-variant-numeric: tabular-nums;
        }
        table.dataTable tbody tr:hover {
          background-color: #FDF8FA !important;
        }
        table.dataTable tbody tr.selected,
        table.dataTable tbody tr.selected td {
          background-color: #FCE7F3 !important;
          color: #500724 !important;
          font-weight: 600;
        }
        .dataTables_wrapper .dataTables_paginate .paginate_button.current,
        .dataTables_wrapper .dataTables_paginate .paginate_button.current:hover {
          background: #831843 !important;
          color: #FFFFFF !important;
          border: 1px solid #831843 !important;
          border-radius: 6px;
        }
      ")),
      tags$script(HTML("
        Shiny.addCustomMessageHandler('updateDashboardLang', function(msg) {
          if (msg.textMap) {
            Object.keys(msg.textMap).forEach(function(id) {
              var el = document.getElementById(id);
              if (el) el.textContent = msg.textMap[id];
            });
          }
          if (msg.sidebar) {
            var map = msg.sidebar;
            Object.keys(map).forEach(function(tabName) {
              var link = document.querySelector('.sidebar-menu a[data-value=\"' + tabName + '\"]');
              if (link) {
                var spans = link.querySelectorAll('span');
                if (spans.length > 0) {
                  spans[0].textContent = map[tabName];
                }
              }
            });
          }
          if (msg.badgeText) {
            var badge = document.querySelector('.sidebar-menu a[data-value=\"tab_artikel\"] .badge');
            if (badge) badge.textContent = msg.badgeText;
          }
        });
      "))
    ),
    
    # --- Top Quick-Navigation Pills & Language Switcher ---
    div(
      class = "top-nav-bar",
      div(class = "top-nav-title", tags$span(id = "lbl_quick_nav", "Quick Navigation:")),
      actionButton("btn_nav_data", "Destinations & Data", icon = icon("umbrella-beach"), class = "btn-nav-pill"),
      actionButton("btn_nav_grafik", "Visualizations", icon = icon("chart-pie"), class = "btn-nav-pill"),
      actionButton("btn_nav_regresi", "Model & Simulator", icon = icon("calculator"), class = "btn-nav-pill"),
      actionButton("btn_nav_artikel", "Research Articles", icon = icon("book-open"), class = "btn-nav-pill"),
      actionButton("btn_nav_bisnis", "Green Business", icon = icon("seedling"), class = "btn-nav-pill"),
      div(
        class = "lang-switch-wrap",
        tags$span(id = "lbl_lang_switch", class = "lang-switch-label", "Language:"),
        radioButtons(
          "lang_switch",
          label = NULL,
          choices = c("EN" = "en", "ID" = "id"),
          selected = "en",
          inline = TRUE
        )
      )
    ),
    
    tabItems(
      # ========================================================================
      # TAB 1: DESTINATIONS & MARINE DATA
      # ========================================================================
      tabItem(
        tabName = "tab_data",
        
        # --- Brief Tourism Problem Statement (Home Overview) ---
        uiOutput("hero_problem_ui"),
        
        # --- Bagian 1: KPI Cards Executive ---
        uiOutput("kpi_data_ui"),
        
        # --- Bagian 2: Penjelajah & Audit Data Destinasi ---
        fluidRow(
          shinydashboard::box(
            width = 12,
            title = tags$span(id = "box_title_explorer", "Marine Destination Explorer (Search, Filter & Audit)"),
            status = "primary",
            
            # Navigasi Kategori Cepat (Pill Buttons)
            div(
              class = "category-filter-container",
              div(id = "lbl_cat_filter", style = "font-weight: 700; font-size: 13px; color: #500724; margin-bottom: 8px;", "Select Destination Category:"),
              radioButtons(
                "filter_kategori_pills",
                label = NULL,
                choices = setNames(c("ALL", unique(data_destinasi$Kategori_Wisata)), c("All Categories", unique(data_destinasi$Kategori_Wisata))),
                selected = "ALL",
                inline = TRUE
              )
            ),
            
            # Search Bar & Mode Tampilan
            fluidRow(
              column(
                width = 5,
                textInput("search_nama_destinasi", NULL, placeholder = "Search destination name (e.g., Raja Ampat, Gili)...")
              ),
              column(
                width = 4,
                radioButtons(
                  "mode_tampilan_data",
                  label = NULL,
                  choices = c("Card View" = "cards", "Audit Table View" = "table"),
                  selected = "cards",
                  inline = TRUE
                )
              ),
              column(
                width = 3,
                div(
                  style = "text-align: right;",
                  downloadButton("btn_download_destinasi", tags$span(id = "lbl_dl_dest", "Export CSV"), class = "btn-nav-pill active")
                )
              )
            ),
            
            hr(style = "margin: 14px 0; border-color: #FCE7F3;"),
            
            # Tampilan Bersyarat: Mode Kartu vs Mode Tabel
            uiOutput("dynamic_data_presentation")
          )
        ),
        
        # --- Bagian 3: Sorotan Destinasi Terpilih (Kawasan Spotlight) ---
        uiOutput("view_spotlight_destinasi"),
        
        # --- Bagian 4: Banner Pengantar Rujukan Artikel Riset ---
        uiOutput("banner_artikel_ui")
      ),
      
      # ========================================================================
      # TAB 2: VISUALIZATIONS & CHARTS
      # ========================================================================
      tabItem(
        tabName = "tab_grafik",
        
        fluidRow(
          shinydashboard::box(
            width = 6,
            title = tags$span(id = "box_title_donut", "Destination Share by Tourism Category"),
            status = "info",
            plotlyOutput("plot_donut_kategori", height = "320px")
          ),
          shinydashboard::box(
            width = 6,
            title = tags$span(id = "box_title_bar", "Annual Waste Volume by Destination (Tons/Year)"),
            status = "info",
            plotlyOutput("plot_bar_sampah", height = "320px")
          )
        ),
        
        fluidRow(
          shinydashboard::box(
            width = 6,
            title = tags$span(id = "box_title_hist", "Tourist Arrival Distribution (Histogram)"),
            status = "primary",
            plotlyOutput("plot_hist_wisatawan", height = "320px")
          ),
          shinydashboard::box(
            width = 6,
            title = tags$span(id = "box_title_bubble", "Hospitality Facilities vs. Tourist Arrivals"),
            status = "primary",
            plotlyOutput("plot_bubble_sarana", height = "320px")
          )
        )
      ),
      
      # ========================================================================
      # TAB 3: REGRESSION MODEL & SIMULATOR
      # ========================================================================
      tabItem(
        tabName = "tab_regresi",
        
        fluidRow(
          # Kolom Grafik Regresi
          shinydashboard::box(
            width = 7,
            title = tags$span(id = "box_title_regplot", "Linear Regression Plot: Waste Volume vs. Tourist Arrivals"),
            status = "success",
            plotlyOutput("plot_regresi_interaktif", height = "360px"),
            br(),
            uiOutput("reg_interp_ui")
          ),
          
          # Kolom Simulator
          shinydashboard::box(
            width = 5,
            title = tags$span(id = "box_title_sim", "Tourist Volume Estimator Simulator"),
            status = "warning",
            
            p(id = "lbl_sim_intro", style = "font-size: 13px; color: #7D5A6A;",
              "Select a quick scenario preset or adjust the slider to simulate projected tourist arrivals:"),
            
            # Preset Skenario Cepat Sekali Klik
            div(
              style = "margin-bottom: 12px;",
              actionButton("btn_preset_low", "Low (30 Tons)", class = "btn-preset"),
              actionButton("btn_preset_mid", "Moderate (75 Tons)", class = "btn-preset"),
              actionButton("btn_preset_high", "High (130 Tons)", class = "btn-preset")
            ),
            
            sliderInput("slider_simulasi_sampah", "Waste Load Scenario (Tons):",
                        min = 20, max = 160, value = 75, step = 5),
            div(
              class = "exec-pred-card",
              tags$span(id = "lbl_pred_title", style = "font-size: 11.5px; font-weight: 700; color: #831843; text-transform: uppercase; letter-spacing: 0.6px;", "Projected Tourist Arrivals"),
              h2(textOutput("txt_prediksi_wisatawan"), style = "color: #500724; font-weight: 800; margin: 8px 0; font-variant-numeric: tabular-nums;"),
              uiOutput("badge_kondisi_prediksi")
            ),
            hr(style = "margin: 16px 0; border-color: #F3DCE7;"),
            h5(id = "lbl_ols_title", style = "font-weight: 700; color: #500724; font-size: 13.5px; margin-bottom: 10px;", "Key OLS Model Statistics"),
            verbatimTextOutput("summary_model_text")
          )
        )
      ),
      
      # ========================================================================
      # TAB 4: LITERATURE & RESEARCH ARTICLES
      # ========================================================================
      tabItem(
        tabName = "tab_artikel",
        
        # --- Ringkasan Eksekutif Artikel (Mini KPIs) ---
        uiOutput("kpi_artikel_ui"),
        
        # --- Pusat Kontrol & Pilihan Pemisahan Artikel ---
        fluidRow(
          column(
            width = 12,
            div(
              class = "article-control-panel",
              div(
                class = "article-control-header",
                div(
                  h4(id = "lbl_art_ctrl_title", style = "margin: 0; font-weight: 800; color: #500724;", "Article Control Center & Separation Options"),
                  p(id = "lbl_art_ctrl_sub", style = "margin: 4px 0 0; font-size: 12.5px; color: #7D5A6A;", 
                    "Customize article grouping by origin/language, presentation layout, or research methodology:")
                ),
                div(
                  downloadButton("btn_download_artikel", tags$span(id = "lbl_dl_art", "Export Filtered Articles (CSV)"), class = "btn-nav-pill active")
                )
              ),
              
              fluidRow(
                # Pilihan 1: Pemisah Kategori Bahasa / Asal Riset
                column(
                  width = 6,
                  div(
                    style = "margin-bottom: 15px;",
                    div(id = "lbl_art_opt1", style = "font-weight: 700; font-size: 13px; color: #500724; margin-bottom: 8px;", "Option 1: Filter by Research Scope:"),
                    div(
                      class = "article-pill-group",
                      radioButtons(
                        "filter_artikel_kategori",
                        label = NULL,
                        choices = c(
                          "All Articles (10)" = "semua",
                          "Indonesian National (5)" = "indonesia",
                          "International English (5)" = "inggris"
                        ),
                        selected = "semua",
                        inline = TRUE
                      )
                    )
                  )
                ),
                
                # Pilihan 2: Format / Mode Pemisahan Tampilan
                column(
                  width = 6,
                  div(
                    style = "margin-bottom: 15px;",
                    div(id = "lbl_art_opt2", style = "font-weight: 700; font-size: 13px; color: #500724; margin-bottom: 8px;", "Option 2: Display Format:"),
                    div(
                      class = "article-pill-group",
                      radioButtons(
                        "mode_tampilan_artikel",
                        label = NULL,
                        choices = c(
                          "Separate Tabs (ID & EN)" = "tabs",
                          "Interactive Cards" = "cards",
                          "Audit Table" = "table",
                          "Side-by-Side Comparison" = "compare"
                        ),
                        selected = "tabs",
                        inline = TRUE
                      )
                    )
                  )
                )
              ),
              
              hr(style = "margin: 10px 0 16px; border-color: #FCE7F3;"),
              
              # Baris Filter Pendekatan Metodologi & Kotak Pencarian
              fluidRow(
                column(
                  width = 4,
                  selectInput(
                    "filter_artikel_metode",
                    label = tags$span(id = "lbl_art_method", style = "font-weight: 700; font-size: 12.5px; color: #500724;", "Filter by Methodology:"),
                    choices = c(
                      "All Methodologies" = "semua",
                      "Quantitative Modeling (DEA / LCA / Regression)" = "kuantitatif",
                      "Field Waste Monitoring (Transect / Audits)" = "lapangan",
                      "Water Quality & Lab Testing (IKA)" = "laboratorium",
                      "GIS Spatial & Satellite Mapping" = "spasial"
                    ),
                    selected = "semua"
                  )
                ),
                column(
                  width = 6,
                  div(
                    style = "margin-top: 24px;",
                    textInput("search_artikel", NULL, placeholder = "Search by title, author, institution, or location...")
                  )
                ),
                column(
                  width = 2,
                  div(
                    style = "margin-top: 24px;",
                    actionButton("btn_reset_artikel_filter", "Reset Filter", class = "btn-nav-pill", style = "width: 100%; text-align: center;")
                  )
                )
              )
            )
          )
        ),
        
        # --- Sorotan Detail Artikel Terpilih (Spotlight Interaktif) ---
        uiOutput("view_spotlight_artikel"),
        
        # --- Tampilan Dinamis Berdasarkan Opsi Pemisahan Terpilih ---
        uiOutput("dynamic_artikel_presentation")
      ),
      
      # ========================================================================
      # TAB 5: GREEN BUSINESS OPPORTUNITIES
      # ========================================================================
      tabItem(
        tabName = "tab_bisnis",
        uiOutput("biz_opportunities_ui")
      )
    )
  )
)

# ==============================================================================
# 3. SERVER LOGIC
# ==============================================================================

server <- function(input, output, session) {
  
  # Reactive Values untuk Item Terpilih & Bahasa (Default: English)
  selected_dest_id    <- reactiveVal(1)
  selected_article_id <- reactiveVal(1)
  lang <- reactive({
    if (is.null(input$lang_switch)) "en" else input$lang_switch
  })
  
  # --- Sinkronisasi Bahasa pada Kontrol Statis & Menu Sidebar ---
  observeEvent(input$lang_switch, {
    l <- input$lang_switch
    is_id <- (l == "id")
    
    updateActionButton(session, "btn_nav_data", label = if (is_id) "Destinasi & Data" else "Destinations & Data")
    updateActionButton(session, "btn_nav_grafik", label = if (is_id) "Visualisasi" else "Visualizations")
    updateActionButton(session, "btn_nav_regresi", label = if (is_id) "Model & Simulator" else "Model & Simulator")
    updateActionButton(session, "btn_nav_artikel", label = if (is_id) "Artikel Riset" else "Research Articles")
    updateActionButton(session, "btn_nav_bisnis", label = if (is_id) "Bisnis Hijau" else "Green Business")
    
    cur_cat <- isolate(input$filter_kategori_pills)
    cat_choices <- setNames(
      c("ALL", unique(data_destinasi$Kategori_Wisata)),
      c(if (is_id) "Semua Kategori" else "All Categories", unique(data_destinasi$Kategori_Wisata))
    )
    updateRadioButtons(session, "filter_kategori_pills", choices = cat_choices, selected = cur_cat, inline = TRUE)
    
    updateTextInput(
      session, "search_nama_destinasi",
      placeholder = if (is_id) "Ketik nama destinasi (contoh: Raja Ampat, Gili)..." else "Search destination name (e.g., Raja Ampat, Gili)..."
    )
    
    cur_mode_data <- isolate(input$mode_tampilan_data)
    data_mode_choices <- if (is_id) {
      c("Mode Kartu" = "cards", "Mode Tabel Audit" = "table")
    } else {
      c("Card View" = "cards", "Audit Table View" = "table")
    }
    updateRadioButtons(session, "mode_tampilan_data", choices = data_mode_choices, selected = cur_mode_data, inline = TRUE)
    
    updateActionButton(session, "btn_preset_low", label = if (is_id) "Rendah (30 Ton)" else "Low (30 Tons)")
    updateActionButton(session, "btn_preset_mid", label = if (is_id) "Sedang (75 Ton)" else "Moderate (75 Tons)")
    updateActionButton(session, "btn_preset_high", label = if (is_id) "Tinggi (130 Ton)" else "High (130 Tons)")
    updateSliderInput(session, "slider_simulasi_sampah", label = if (is_id) "Skenario Beban Sampah (Ton):" else "Waste Load Scenario (Tons):")
    
    cur_art_kat <- isolate(input$filter_artikel_kategori)
    art_kat_choices <- if (is_id) {
      c("Semua Artikel (10)" = "semua", "Riset Nasional Indonesia (5)" = "indonesia", "Jurnal Internasional Inggris (5)" = "inggris")
    } else {
      c("All Articles (10)" = "semua", "Indonesian National (5)" = "indonesia", "International English (5)" = "inggris")
    }
    updateRadioButtons(session, "filter_artikel_kategori", choices = art_kat_choices, selected = cur_art_kat, inline = TRUE)
    
    cur_art_mode <- isolate(input$mode_tampilan_artikel)
    art_mode_choices <- if (is_id) {
      c("Tab Terpisah (ID & EN)" = "tabs", "Kartu Riset" = "cards", "Tabel Audit" = "table", "Komparasi Berdampingan" = "compare")
    } else {
      c("Separate Tabs (ID & EN)" = "tabs", "Interactive Cards" = "cards", "Audit Table" = "table", "Side-by-Side Comparison" = "compare")
    }
    updateRadioButtons(session, "mode_tampilan_artikel", choices = art_mode_choices, selected = cur_art_mode, inline = TRUE)
    
    cur_art_met <- isolate(input$filter_artikel_metode)
    art_met_choices <- if (is_id) {
      c(
        "Semua Ragam Metodologi" = "semua",
        "Pemodelan Kuantitatif (DEA / LCA / Regresi)" = "kuantitatif",
        "Pemantauan Sampah Lapangan (Transek / Timbangan)" = "lapangan",
        "Uji Kualitas Lingkungan & Kimia Air (IKA)" = "laboratorium",
        "Pemetaan Spasial Satelit (GIS)" = "spasial"
      )
    } else {
      c(
        "All Methodologies" = "semua",
        "Quantitative Modeling (DEA / LCA / Regression)" = "kuantitatif",
        "Field Waste Monitoring (Transect / Audits)" = "lapangan",
        "Water Quality & Lab Testing (IKA)" = "laboratorium",
        "GIS Spatial & Satellite Mapping" = "spasial"
      )
    }
    updateSelectInput(session, "filter_artikel_metode", choices = art_met_choices, selected = cur_art_met)
    updateTextInput(
      session, "search_artikel",
      placeholder = if (is_id) "Cari kata kunci judul, penulis, instansi, atau lokasi..." else "Search by title, author, institution, or location..."
    )
    updateActionButton(session, "btn_reset_artikel_filter", label = if (is_id) "Reset Filter" else "Reset Filter")
    
    session$sendCustomMessage("updateDashboardLang", list(
      sidebar = list(
        tab_data    = if (is_id) "Destinasi & Data Bahari" else "Destinations & Marine Data",
        tab_grafik  = if (is_id) "Visualisasi & Grafik" else "Visualizations & Charts",
        tab_regresi = if (is_id) "Model Regresi & Simulator" else "Regression & Simulator",
        tab_artikel = if (is_id) "Kajian Literatur & Artikel" else "Literature & Articles",
        tab_bisnis  = if (is_id) "Peluang Bisnis Hijau" else "Green Business"
      ),
      badgeText = if (is_id) "10 Riset" else "10 Studies",
      textMap = list(
        navbar_problem_title = if (is_id) "Analisis Timbulan Sampah & Daya Dukung Lingkungan Pariwisata" else "Tourism Waste Generation & Environmental Carrying Capacity Analysis",
        navbar_problem_sub   = if (is_id) "Dampak Intensitas Wisatawan terhadap Volume Sampah di Destinasi Pesisir, Sungai, Alam & Urban" else "Impact of Visitor Intensity on Waste Volume Across Coastal, River, Nature & Urban Destinations",
        lbl_quick_nav        = if (is_id) "Navigasi Cepat:" else "Quick Navigation:",
        lbl_lang_switch    = if (is_id) "Bahasa:" else "Language:",
        box_title_explorer = if (is_id) "Penjelajah Destinasi Bahari (Cari, Filter & Audit)" else "Marine Destination Explorer (Search, Filter & Audit)",
        lbl_cat_filter     = if (is_id) "Pilih Kategori Kawasan:" else "Select Destination Category:",
        lbl_dl_dest        = if (is_id) "Ekspor CSV" else "Export CSV",
        box_title_donut    = if (is_id) "Proporsi Destinasi per Kategori Wisata" else "Destination Share by Tourism Category",
        box_title_bar      = if (is_id) "Volume Beban Sampah per Kawasan (Ton/Thn)" else "Annual Waste Volume by Destination (Tons/Year)",
        box_title_hist     = if (is_id) "Sebaran Kunjungan Wisatawan (Histogram)" else "Tourist Arrival Distribution (Histogram)",
        box_title_bubble   = if (is_id) "Hubungan Fasilitas Hotel/Resto vs Wisatawan" else "Hospitality Facilities vs. Tourist Arrivals",
        box_title_regplot  = if (is_id) "Plot Regresi Linier: Volume Sampah vs Wisatawan" else "Linear Regression Plot: Waste Volume vs. Tourist Arrivals",
        box_title_sim      = if (is_id) "Simulator Estimasi Wisatawan" else "Tourist Volume Estimator Simulator",
        lbl_sim_intro      = if (is_id) "Pilih skenario cepat atau geser slider untuk mensimulasikan proyeksi kunjungan wisatawan:" else "Select a quick scenario preset or adjust the slider to simulate projected tourist arrivals:",
        lbl_pred_title     = if (is_id) "Proyeksi Kunjungan Wisatawan" else "Projected Tourist Arrivals",
        lbl_ols_title      = if (is_id) "Statistik Kunci Model OLS" else "Key OLS Model Statistics",
        lbl_art_ctrl_title = if (is_id) "Pusat Kontrol & Pilihan Pemisahan Artikel" else "Article Control Center & Separation Options",
        lbl_art_ctrl_sub   = if (is_id) "Sesuaikan opsi pemisahan berdasarkan kategori bahasa, mode penyajian data, atau metodologi analisis:" else "Customize article grouping by origin/language, presentation layout, or research methodology:",
        lbl_dl_art         = if (is_id) "Ekspor Artikel Terfilter (CSV)" else "Export Filtered Articles (CSV)",
        lbl_art_opt1       = if (is_id) "Pilihan 1: Pemisahan Kategori Artikel:" else "Option 1: Filter by Research Scope:",
        lbl_art_opt2       = if (is_id) "Pilihan 2: Format Mode Tampilan:" else "Option 2: Display Format:",
        lbl_art_method     = if (is_id) "Filter Pendekatan Metodologi:" else "Filter by Methodology:"
      )
    ))
  }, ignoreInit = TRUE)
  
  # --- Sidebar Project Card ---
  output$sidebar_project_card_ui <- renderUI({
    is_id <- (lang() == "id")
    div(
      style = "padding: 0 18px;",
      div(
        style = "background: linear-gradient(145deg, #500724 0%, #831843 100%); border-radius: 14px; padding: 18px 16px; border: 1px solid rgba(251, 207, 232, 0.28); box-shadow: 0 8px 20px rgba(80, 7, 36, 0.18); text-align: left;",
        div(
          style = "display: flex; align-items: center; gap: 10px; margin-bottom: 8px;",
          span(style = "display: inline-flex; align-items: center; justify-content: center; width: 34px; height: 34px; border-radius: 10px; background: rgba(255,255,255,0.14); font-size: 17px;", "🌊"),
          div(
            h5(style = "margin: 0; font-weight: 700; color: #FFFFFF; font-size: 13.5px; letter-spacing: 0.2px;", "Kelompok 6 Project"),
            p(style = "margin: 2px 0 0; font-size: 11px; color: #FBCFE8; font-weight: 500;", "Marine Eco-Tourism Suite")
          )
        ),
        p(style = "margin: 0 0 12px; font-size: 11.5px; color: #FCE7F3; line-height: 1.45;",
          if (is_id) "Platform analitik beban limbah & daya dukung wisata bahari terpadu." else "Integrated analytics platform for marine tourism waste load & carrying capacity."),
        div(
          style = "display: inline-block; padding: 4px 10px; background: rgba(251, 207, 232, 0.16); border-radius: 6px; font-size: 10.5px; font-weight: 700; color: #FBCFE8; border: 1px solid rgba(251, 207, 232, 0.35); letter-spacing: 0.3px;",
          if (is_id) "10 KAWASAN • 10 ARTIKEL RISET" else "10 DESTINATIONS • 10 STUDIES"
        )
      )
    )
  })
  
  # --- Home Page: Brief Description of the Tourism Problem ---
  output$hero_problem_ui <- renderUI({
    is_id <- (lang() == "id")
    div(
      class = "hero-problem-card",
      div(
        class = "hero-problem-eyebrow",
        if (is_id) "LATAR BELAKANG MASALAH PARIWISATA • EKOWISATA BAHARI" else "TOURISM PROBLEM OVERVIEW • MARINE ECO-TOURISM"
      ),
      h3(
        class = "hero-problem-title",
        if (is_id) "Mengatasi Akumulasi Sampah & Daya Dukung Lingkungan pada Pariwisata Bahari" else "Addressing Waste Accumulation & Carrying Capacity in Marine Tourism"
      ),
      p(
        class = "hero-problem-desc",
        if (is_id) {
          "Pertumbuhan pesat wisata bahari dan pesisir meningkatkan intensitas kunjungan wisatawan, pembangunan hotel/restoran, serta durasi tinggal—yang secara langsung memicu lonjakan timbulan sampah padat dan plastik di kawasan pulau wisata, estuari, dan taman terumbu karang. Tanpa pengelolaan limbah terpadu dan pengendalian daya dukung lingkungan, pencemaran laut mengancam ekosistem pesisir dan keberlanjutan ekonomi pariwisata. Dashboard ini menyajikan audit 10 destinasi bahari, pemodelan regresi OLS, sintesis 10 artikel ilmiah, serta strategi bisnis hijau berbasis ekonomi sirkular."
        } else {
          "Rapid growth in coastal and marine tourism increases visitor density, hospitality infrastructure, and length of stay—directly driving higher solid and plastic waste generation across island resorts, estuaries, and coral reef parks. Without integrated waste infrastructure and environmental carrying-capacity controls, marine pollution threatens fragile coastal ecosystems and long-term tourism sustainability. This dashboard integrates empirical data from 10 marine destinations, OLS regression modeling, 10 scientific references, and circular green business strategies."
        }
      ),
      div(
        class = "hero-problem-tags",
        span(class = "hero-tag-pill", if (is_id) "10 Destinasi Pesisir & Bahari" else "10 Coastal & Marine Destinations"),
        span(class = "hero-tag-pill", if (is_id) "Pemodelan Regresi OLS (Sampah vs Turis)" else "OLS Regression Modeling (Waste vs. Visitors)"),
        span(class = "hero-tag-pill", if (is_id) "10 Kajian Literatur Nasional & Internasional" else "10 National & International Research Articles")
      )
    )
  })
  
  # --- Tab 1 KPI Cards ---
  output$kpi_data_ui <- renderUI({
    is_id <- (lang() == "id")
    fluidRow(
      column(
        width = 3,
        div(
          class = "exec-kpi-card kpi-berry",
          div(
            div(class = "exec-kpi-title", if (is_id) "Destinasi Terdaftar" else "Registered Destinations"),
            div(class = "exec-kpi-val", nrow(data_destinasi))
          ),
          div(class = "exec-kpi-icon", icon("umbrella-beach"))
        )
      ),
      column(
        width = 3,
        div(
          class = "exec-kpi-card kpi-rose",
          div(
            div(class = "exec-kpi-title", if (is_id) "Rata-rata Wisatawan" else "Avg. Tourist Arrivals"),
            div(class = "exec-kpi-val", paste0(round(mean(data_destinasi$Wisatawan_Ribu_Jiwa), 1), "k"))
          ),
          div(class = "exec-kpi-icon", icon("users"))
        )
      ),
      column(
        width = 3,
        div(
          class = "exec-kpi-card kpi-pink",
          div(
            div(class = "exec-kpi-title", if (is_id) "Rerata Beban Sampah" else "Avg. Waste Volume"),
            div(class = "exec-kpi-val", paste0(round(mean(data_destinasi$Volume_Sampah_Ton), 1), " T"))
          ),
          div(class = "exec-kpi-icon", icon("recycle"))
        )
      ),
      column(
        width = 3,
        div(
          class = "exec-kpi-card kpi-mauve",
          div(
            div(class = "exec-kpi-title", if (is_id) "Rerata Lama Tinggal" else "Avg. Length of Stay"),
            div(class = "exec-kpi-val", paste0(round(mean(data_destinasi$Lama_Tinggal_Hari), 1), if (is_id) " Hr" else " Days"))
          ),
          div(class = "exec-kpi-icon", icon("clock"))
        )
      )
    )
  })
  
  # --- Tab 1 Literature Banner ---
  output$banner_artikel_ui <- renderUI({
    is_id <- (lang() == "id")
    fluidRow(
      column(
        width = 12,
        div(
          style = "background: linear-gradient(135deg, #FFFFFF 0%, #FDF2F8 100%); border-radius: 14px; padding: 20px 24px; border: 1px solid #FBCFE8; border-left: 4px solid #BE185D; box-shadow: 0 2px 10px rgba(131, 24, 67, 0.04); display: flex; align-items: center; justify-content: space-between; flex-wrap: wrap; gap: 14px; margin-bottom: 24px;",
          div(
            style = "max-width: 780px;",
            h4(style = "margin: 0 0 6px; font-weight: 700; color: #500724; font-size: 16px;",
               if (is_id) "Kajian Literatur & Artikel Riset Terintegrasi" else "Integrated Literature Review & Research Articles"),
            p(style = "margin: 0; font-size: 13px; color: #523A46; line-height: 1.55;",
              if (is_id) {
                tagList("Seluruh basis data 10 artikel ilmiah (5 riset nasional & 5 jurnal internasional) tersedia pada ",
                        strong("ruang khusus tersendiri"), " dengan pemisahan kategori bahasa, mode tab mandiri, kartu ringkasan, maupun komparasi berdampingan.")
              } else {
                tagList("The complete database of 10 scientific papers (5 Indonesian national studies & 5 international journals) is organized in a ",
                        strong("dedicated workspace"), " with scope filters, separate tabs, interactive summary cards, and side-by-side comparison.")
              })
          ),
          actionButton(
            "btn_jump_to_articles",
            if (is_id) "Buka Kajian Artikel" else "Open Research Articles",
            icon = icon("arrow-right"),
            class = "btn-nav-pill active",
            style = "font-size: 13px !important; padding: 9px 18px !important;"
          )
        )
      )
    )
  })
  
  # --- Tab 3 Interpretation Card ---
  output$reg_interp_ui <- renderUI({
    is_id <- (lang() == "id")
    div(
      style = "background: #FDF8FA; border: 1px solid #F3DCE7; border-left: 4px solid #BE185D; padding: 14px 18px; border-radius: 10px;",
      p(style = "margin: 0; font-size: 13px; color: #523A46; line-height: 1.55;",
        strong(if (is_id) "Interpretasi Model: " else "Model Interpretation: ", style = "color: #500724;"),
        if (is_id) {
          "Data empiris mengonfirmasi keterikatan kuat antara skala destinasi dan volume timbulan sampah laut. Semakin tinggi intensitas pengunjung, semakin mendesak sistem tata kelola limbah mandiri diterapkan."
        } else {
          "Empirical data confirms a strong linear relationship between destination scale and marine waste volume. Higher visitor intensity demands urgent autonomous waste management systems to preserve carrying capacity."
        })
    )
  })
  
  # --- Tab 4 Article KPIs ---
  output$kpi_artikel_ui <- renderUI({
    is_id <- (lang() == "id")
    fluidRow(
      column(
        width = 3,
        div(
          class = "exec-kpi-card kpi-berry",
          div(
            div(class = "exec-kpi-title", if (is_id) "Total Artikel Riset" else "Total Research Articles"),
            div(class = "exec-kpi-val", nrow(data_artikel))
          ),
          div(class = "exec-kpi-icon", icon("book-open"))
        )
      ),
      column(
        width = 3,
        div(
          class = "exec-kpi-card kpi-rose",
          div(
            div(class = "exec-kpi-title", if (is_id) "Riset Nasional (ID)" else "National Studies (ID)"),
            div(class = "exec-kpi-val", sum(grepl("indonesia", tolower(data_artikel$Kategori))))
          ),
          div(class = "exec-kpi-icon", icon("flag"))
        )
      ),
      column(
        width = 3,
        div(
          class = "exec-kpi-card kpi-pink",
          div(
            div(class = "exec-kpi-title", if (is_id) "Jurnal Internasional (EN)" else "International Journals (EN)"),
            div(class = "exec-kpi-val", sum(grepl("inggris", tolower(data_artikel$Kategori))))
          ),
          div(class = "exec-kpi-icon", icon("globe"))
        )
      ),
      column(
        width = 3,
        div(
          class = "exec-kpi-card kpi-mauve",
          div(
            div(class = "exec-kpi-title", if (is_id) "Pendekatan Riset" else "Research Approaches"),
            div(class = "exec-kpi-val", if (is_id) "6+ Metode" else "6+ Methods")
          ),
          div(class = "exec-kpi-icon", icon("flask"))
        )
      )
    )
  })
  
  # --- Tab 5 Green Business Opportunities ---
  output$biz_opportunities_ui <- renderUI({
    is_id <- (lang() == "id")
    tagList(
      fluidRow(
        shinydashboard::box(
          width = 12,
          title = if (is_id) "Inovasi Model Bisnis Berkelanjutan (Mitigasi Sampah Bahari)" else "Sustainable Business Model Innovations (Marine Waste Mitigation)",
          p(style = "color: #7D5A6A; margin-bottom: 0;",
            if (is_id) {
              "Sintesis temuan dari data lapangan destinasi dan kompilasi literatur riset mengidentifikasi 4 peluang usaha ramah lingkungan dengan prospek pasar tinggi:"
            } else {
              "Synthesizing empirical destination audits and scientific literature reveals 4 high-potential green business models for marine eco-tourism:"
            })
        )
      ),
      fluidRow(
        column(
          width = 6,
          div(
            class = "exec-biz-box",
            span(style = "background-color: #FCE7F3; color: #9D174D; border: 1px solid #FBCFE8; padding: 4px 10px; border-radius: 6px; font-size: 11px; font-weight: 700; letter-spacing: 0.3px;", "B2B / B2G SAAS"),
            h4(if (is_id) "1. Platform Bank Data Sampah Terintegrasi" else "1. Integrated Waste Data Bank Platform"),
            p(strong(if (is_id) "Kebutuhan Pasar:" else "Market Need:"), if (is_id) " Kawasan pulau wisata belum memiliki audit data limbah terpadu." else " Island tourism hubs lack standardized, auditable waste tracking."),
            p(strong(if (is_id) "Model Layanan:" else "Service Model:"), if (is_id) " Perangkat lunak pelaporan ESG dan neraca limbah real-time untuk resor, phinisi, dan dinas pariwisata." else " Cloud ESG reporting and real-time waste balance software for resorts, liveaboards, and tourism boards."),
            p(strong(if (is_id) "Monetisasi:" else "Monetization:"), if (is_id) " Biaya lisensi langganan tahunan (Cloud SaaS) + jasa konsultasi sertifikasi lingkungan." else " Annual Cloud SaaS subscription fees + eco-certification consulting.")
          )
        ),
        column(
          width = 6,
          div(
            class = "exec-biz-box",
            span(style = "background-color: #ECFDF5; color: #047857; border: 1px solid #A7F3D0; padding: 4px 10px; border-radius: 6px; font-size: 11px; font-weight: 700; letter-spacing: 0.3px;", "CIRCULAR HARDWARE"),
            h4(if (is_id) "2. Solar Micro-Recycling Hub Pulau Terpencil" else "2. Remote Island Solar Micro-Recycling Hub"),
            p(strong(if (is_id) "Kebutuhan Pasar:" else "Market Need:"), if (is_id) " Biaya logistik kapal pengangkut sampah dari pulau kecil kembali ke daratan sangat mahal." else " Marine freight costs for transporting unsorted waste back to mainland landfills are prohibitively high."),
            p(strong(if (is_id) "Model Layanan:" else "Service Model:"), if (is_id) " Fasilitas pencacah dan pemadat plastik mandiri bertenaga surya langsung di pulau wisata." else " Autonomous solar-powered plastic shredding and compacting micro-facilities deployed directly on islands."),
            p(strong(if (is_id) "Monetisasi:" else "Monetization:"), if (is_id) " Penjualan biji plastik daur ulang ke industri + retribusi pengolahan resor." else " Recycled plastic pellet sales + resort waste-processing service fees.")
          )
        )
      ),
      fluidRow(
        column(
          width = 6,
          div(
            class = "exec-biz-box",
            span(style = "background-color: #FFFBEB; color: #B45309; border: 1px solid #FDE68A; padding: 4px 10px; border-radius: 6px; font-size: 11px; font-weight: 700; letter-spacing: 0.3px;", "GREEN SUPPLY CHAIN"),
            h4(if (is_id) "3. Green Amenities & Bioplastik Pesisir" else "3. Coastal Green Amenities & Seaweed Bioplastics"),
            p(strong(if (is_id) "Kebutuhan Pasar:" else "Market Need:"), if (is_id) " Tekanan regulasi pelarangan botol dan alat makan plastik sekali pakai di kawasan konservasi bahari." else " Stricter regulations banning single-use plastic bottles and cutlery in marine conservation zones."),
            p(strong(if (is_id) "Model Layanan:" else "Service Model:"), if (is_id) " Penyedia tumbler ramah lingkungan, dispenser air minum pintar dermaga, dan kemasan berbasis rumput laut." else " Eco-tumbler supply, smart dockside water refill stations, and seaweed-based biodegradable packaging."),
            p(strong(if (is_id) "Monetisasi:" else "Monetization:"), if (is_id) " Penjualan grosir ke operator kapal wisata + sistem bagi hasil dispenser air di pelabuhan." else " B2B wholesale to tour boat operators + revenue-sharing smart refill kiosks at harbors.")
          )
        ),
        column(
          width = 6,
          div(
            class = "exec-biz-box",
            span(style = "background-color: #FDF2F8; color: #831843; border: 1px solid #FBCFE8; padding: 4px 10px; border-radius: 6px; font-size: 11px; font-weight: 700; letter-spacing: 0.3px;", "CLIMATE FINTECH"),
            h4(if (is_id) "4. Agregator Kredit Plastik (Plastic Offset)" else "4. Marine Plastic Credit Aggregator"),
            p(strong(if (is_id) "Kebutuhan Pasar:" else "Market Need:"), if (is_id) " Korporasi membutuhkan kredit netralitas plastik untuk memenuhi target emisi/ESG." else " Corporations seek verified plastic neutrality credits to meet ESG and sustainability mandates."),
            p(strong(if (is_id) "Model Layanan:" else "Service Model:"), if (is_id) " Menghubungkan komunitas nelayan pemungut sampah pantai dengan korporasi melalui sertifikat kredit plastik." else " Connects coastal fisherfolk waste-collection collectives with corporate buyers via audited plastic offset certificates."),
            p(strong(if (is_id) "Monetisasi:" else "Monetization:"), if (is_id) " Biaya perantara transaksi (15-20%) untuk setiap metrik ton sertifikat kredit plastik." else " Transaction brokerage fee (15–20%) per metric ton of verified plastic offset certificates.")
          )
        )
      )
    )
  })
  
  # --- Logika Navigasi Cepat (Tombol Atas) ---
  observeEvent(input$btn_nav_data, { updateTabItems(session, "side_tabs", "tab_data") })
  observeEvent(input$btn_nav_grafik, { updateTabItems(session, "side_tabs", "tab_grafik") })
  observeEvent(input$btn_nav_regresi, { updateTabItems(session, "side_tabs", "tab_regresi") })
  observeEvent(input$btn_nav_artikel, { updateTabItems(session, "side_tabs", "tab_artikel") })
  observeEvent(input$btn_nav_bisnis, { updateTabItems(session, "side_tabs", "tab_bisnis") })
  observeEvent(input$btn_jump_to_articles, { updateTabItems(session, "side_tabs", "tab_artikel") })
  
  # --- Logika Reset Filter Artikel ---
  observeEvent(input$btn_reset_artikel_filter, {
    updateRadioButtons(session, "filter_artikel_kategori", selected = "semua")
    updateRadioButtons(session, "mode_tampilan_artikel", selected = "tabs")
    updateSelectInput(session, "filter_artikel_metode", selected = "semua")
    updateTextInput(session, "search_artikel", value = "")
  })
  
  # --- Logika Preset Simulator Cepat ---
  observeEvent(input$btn_preset_low, { updateSliderInput(session, "slider_simulasi_sampah", value = 30) })
  observeEvent(input$btn_preset_mid, { updateSliderInput(session, "slider_simulasi_sampah", value = 75) })
  observeEvent(input$btn_preset_high, { updateSliderInput(session, "slider_simulasi_sampah", value = 130) })
  
  # ----------------------------------------------------------------------------
  # FILTER DATA DESTINASI REAKTIF
  # ----------------------------------------------------------------------------
  data_destinasi_filtered <- reactive({
    df <- data_destinasi
    if (!is.null(input$filter_kategori_pills) && input$filter_kategori_pills != "ALL") {
      df <- df %>% filter(Kategori_Wisata == input$filter_kategori_pills)
    }
    if (!is.null(input$search_nama_destinasi) && nzchar(trimws(input$search_nama_destinasi))) {
      keyword <- tolower(trimws(input$search_nama_destinasi))
      df <- df %>% filter(grepl(keyword, tolower(Nama_Destinasi)))
    }
    df
  })
  
  # Observer Klik Kartu Destinasi Dinamis
  observe({
    lapply(1:nrow(data_destinasi), function(i) {
      dest_id <- data_destinasi$ID[i]
      btn_name <- paste0("btn_pilih_dest_", dest_id)
      observeEvent(input[[btn_name]], {
        selected_dest_id(dest_id)
      }, ignoreInit = TRUE)
    })
  })
  
  # Klik Baris Tabel Destinasi
  observeEvent(input$tabel_destinasi_view_rows_selected, {
    row_idx <- input$tabel_destinasi_view_rows_selected
    if (!is.null(row_idx) && length(row_idx) > 0) {
      cur_df <- data_destinasi_filtered()
      if (row_idx <= nrow(cur_df)) {
        selected_dest_id(cur_df$ID[row_idx])
      }
    }
  })
  
  # --- SPOTLIGHT PANEL: Detail Destinasi Terpilih ---
  output$view_spotlight_destinasi <- renderUI({
    is_id <- (lang() == "id")
    id <- selected_dest_id()
    item <- data_destinasi %>% filter(ID == id)
    if (nrow(item) == 0) item <- data_destinasi[1, ]
    
    badge_cls <- ifelse(item$Status_Risiko == "Kritis", "badge-kritis",
                 ifelse(item$Status_Risiko == "Moderat", "badge-moderat", "badge-terkendali"))
    risk_lbl <- format_risk_label(item$Status_Risiko, lang())
    
    div(
      class = "spotlight-box",
      div(
        class = "spotlight-header",
        div(
          h3(style = "margin: 0; font-weight: 800; color: #500724; font-size: 19px;",
             paste(if (is_id) "Profil Kawasan:" else "Destination Profile:", item$Nama_Destinasi)),
          p(style = "margin: 4px 0 0; color: #7D5A6A; font-weight: 600; font-size: 13px;",
            paste(if (is_id) "Kategori Kawasan:" else "Tourism Category:", item$Kategori_Wisata))
        ),
        div(
          span(class = badge_cls, paste(if (is_id) "Status Limbah:" else "Waste Status:", risk_lbl))
        )
      ),
      fluidRow(
        column(
          width = 3,
          div(
            class = "spotlight-metric-box",
            div(style = "font-size: 11px; font-weight: 700; color: #7D5A6A; text-transform: uppercase; letter-spacing: 0.4px;",
                if (is_id) "Kunjungan Turis" else "Tourist Arrivals"),
            div(style = "font-size: 22px; font-weight: 800; color: #831843; margin: 4px 0;", paste(item$Wisatawan_Ribu_Jiwa, "k")),
            div(style = "font-size: 11px; color: #7D5A6A;",
                if (is_id) "Ribu Jiwa / Tahun" else "Thousand Visitors / Year")
          )
        ),
        column(
          width = 3,
          div(
            class = "spotlight-metric-box",
            div(style = "font-size: 11px; font-weight: 700; color: #7D5A6A; text-transform: uppercase; letter-spacing: 0.4px;",
                if (is_id) "Beban Timbulan" else "Waste Load"),
            div(style = "font-size: 22px; font-weight: 800; color: #BE185D; margin: 4px 0;", paste(item$Volume_Sampah_Ton, "T")),
            div(style = "font-size: 11px; color: #7D5A6A;",
                if (is_id) "Ton Sampah / Tahun" else "Tons of Waste / Year")
          )
        ),
        column(
          width = 3,
          div(
            class = "spotlight-metric-box",
            div(style = "font-size: 11px; font-weight: 700; color: #7D5A6A; text-transform: uppercase; letter-spacing: 0.4px;",
                if (is_id) "Rasio Sampah/Turis" else "Waste / Tourist Ratio"),
            div(style = "font-size: 22px; font-weight: 800; color: #B45309; margin: 4px 0;", paste(item$Rasio_Sampah_Kg_Turis, "Kg")),
            div(style = "font-size: 11px; color: #7D5A6A;",
                if (is_id) "Sampah per Wisatawan" else "Waste per Visitor")
          )
        ),
        column(
          width = 3,
          div(
            class = "spotlight-metric-box",
            div(style = "font-size: 11px; font-weight: 700; color: #7D5A6A; text-transform: uppercase; letter-spacing: 0.4px;",
                if (is_id) "Fasilitas & Durasi" else "Facilities & Stay"),
            div(style = "font-size: 22px; font-weight: 800; color: #9D174D; margin: 4px 0;",
                paste(item$Jumlah_Hotel_Resto, if (is_id) "Unit" else "Units")),
            div(style = "font-size: 11px; color: #7D5A6A;",
                paste(if (is_id) "Rerata:" else "Avg:", item$Lama_Tinggal_Hari, if (is_id) "Hari Tinggal" else "Days Stay"))
          )
        )
      )
    )
  })
  
  # --- TAMPILAN DINAMIS DATA DESTINASI (KARTU vs TABEL) ---
  output$dynamic_data_presentation <- renderUI({
    is_id <- (lang() == "id")
    mode <- input$mode_tampilan_data
    df <- data_destinasi_filtered()
    
    if (nrow(df) == 0) {
      return(
        div(
          style = "text-align: center; padding: 40px; color: #9D6B82;",
          h4(if (is_id) "Tidak ada destinasi yang cocok dengan kata kunci atau filter Anda." else "No destinations match your search or category filter."),
          p(if (is_id) "Silakan pilih 'Semua Kategori' atau hapus kata pencarian." else "Please select 'All Categories' or clear your search query.")
        )
      )
    }
    
    if (mode == "cards") {
      sel_id <- selected_dest_id()
      cards_list <- lapply(1:nrow(df), function(i) {
        row <- df[i, ]
        is_sel <- (row$ID == sel_id)
        card_cls <- if (is_sel) "dest-card selected" else "dest-card"
        badge_cls <- ifelse(row$Status_Risiko == "Kritis", "badge-kritis",
                     ifelse(row$Status_Risiko == "Moderat", "badge-moderat", "badge-terkendali"))
        risk_lbl <- format_risk_label(row$Status_Risiko, lang())
        
        column(
          width = 4,
          div(
            class = card_cls,
            div(
              style = "display: flex; justify-content: space-between; align-items: flex-start;",
              div(
                div(class = "dest-card-title", row$Nama_Destinasi),
                div(class = "dest-card-meta", row$Kategori_Wisata)
              ),
              span(class = badge_cls, risk_lbl)
            ),
            div(
              class = "dest-card-stat",
              span(if (is_id) "Kunjungan:" else "Visitors:"),
              strong(paste(row$Wisatawan_Ribu_Jiwa, if (is_id) "ribu" else "k"))
            ),
            div(
              class = "dest-card-stat",
              span(if (is_id) "Timbulan Sampah:" else "Waste Volume:"),
              strong(paste(row$Volume_Sampah_Ton, if (is_id) "ton" else "tons"))
            ),
            div(
              class = "dest-card-stat",
              span(if (is_id) "Hotel & Resto:" else "Hotels & Resto:"),
              strong(paste(row$Jumlah_Hotel_Resto, if (is_id) "unit" else "units"))
            ),
            actionButton(
              inputId = paste0("btn_pilih_dest_", row$ID),
              label = if (is_sel) {
                if (is_id) "✓ Sedang Dipilih" else "✓ Selected"
              } else {
                if (is_id) "Sorot Rincian" else "Inspect Details"
              },
              class = "dest-card-btn"
            )
          )
        )
      })
      fluidRow(cards_list)
    } else {
      DTOutput("tabel_destinasi_view")
    }
  })
  
  # Render DT Tabel Lengkap Destinasi
  output$tabel_destinasi_view <- renderDT({
    is_id <- (lang() == "id")
    df <- data_destinasi_filtered() %>%
      select(ID, Nama_Destinasi, Kategori_Wisata, Wisatawan_Ribu_Jiwa, Volume_Sampah_Ton, Jumlah_Hotel_Resto, Lama_Tinggal_Hari, Rasio_Sampah_Kg_Turis, Status_Risiko)
    df$Status_Risiko <- format_risk_label(df$Status_Risiko, lang())
    col_names <- if (is_id) {
      c("ID", "Nama Destinasi", "Kategori", "Wisatawan (Ribu)", "Sampah (Ton)", "Hotel/Resto", "Lama Tinggal (Hr)", "Rasio (Kg/Turis)", "Status")
    } else {
      c("ID", "Destination", "Category", "Tourists (k)", "Waste (Tons)", "Hotels/Resto", "Stay (Days)", "Ratio (Kg/Visitor)", "Status")
    }
    datatable(
      df,
      colnames = col_names,
      selection = "single",
      rownames = FALSE,
      options = list(
        pageLength = 8,
        scrollX = TRUE,
        dom = "tp"
      )
    ) %>%
      formatRound(columns = c(4, 5, 7, 8), digits = 2)
  })
  
  # Download Data Destinasi
  output$btn_download_destinasi <- downloadHandler(
    filename = function() {
      paste0("Marine_Destinations_Kelompok6_", Sys.Date(), ".csv")
    },
    content = function(file) {
      write.csv(data_destinasi_filtered(), file, row.names = FALSE)
    }
  )
  
  # ----------------------------------------------------------------------------
  # FILTER & REAKTIF KAJIAN LITERATUR & ARTIKEL
  # ----------------------------------------------------------------------------
  data_artikel_filtered <- reactive({
    df <- data_artikel
    
    kat <- input$filter_artikel_kategori
    if (kat == "indonesia") {
      df <- df %>% filter(grepl("indonesia", tolower(Kategori)))
    } else if (kat == "inggris") {
      df <- df %>% filter(grepl("inggris", tolower(Kategori)))
    }
    
    met <- input$filter_artikel_metode
    if (met == "kuantitatif") {
      df <- df %>% filter(grepl("dea|lca|regression|regresi|footprint", tolower(Metode_Penelitian)))
    } else if (met == "lapangan") {
      df <- df %>% filter(grepl("transect|survei|timbangan|pemantauan|neraca", tolower(Metode_Penelitian)))
    } else if (met == "laboratorium") {
      df <- df %>% filter(grepl("lab|mutu|kualitas air|ika|kimia", tolower(Metode_Penelitian)))
    } else if (met == "spasial") {
      df <- df %>% filter(grepl("gis|satelit|spasial|citra", tolower(Metode_Penelitian)))
    }
    
    if (!is.null(input$search_artikel) && nzchar(trimws(input$search_artikel))) {
      kw <- tolower(trimws(input$search_artikel))
      df <- df %>% filter(
        grepl(kw, tolower(Judul_Artikel)) |
        grepl(kw, tolower(Penulis_Tahun)) |
        grepl(kw, tolower(Metode_Penelitian)) |
        grepl(kw, tolower(Lokasi_Sumber_Data))
      )
    }
    
    df
  })
  
  # Observer Klik Kartu Artikel
  observe({
    lapply(1:nrow(data_artikel), function(i) {
      art_id <- data_artikel$No[i]
      btn_name <- paste0("btn_pilih_art_", art_id)
      observeEvent(input[[btn_name]], {
        selected_article_id(art_id)
      }, ignoreInit = TRUE)
    })
  })
  
  # Observer Klik Tabel Artikel (Semua Mode Tabel)
  observeEvent(input$tabel_artikel_all_rows_selected, {
    row_idx <- input$tabel_artikel_all_rows_selected
    if (!is.null(row_idx) && length(row_idx) > 0) {
      cur_df <- data_artikel_filtered()
      if (row_idx <= nrow(cur_df)) {
        selected_article_id(cur_df$No[row_idx])
      }
    }
  })
  
  observeEvent(input$tabel_literatur_id_view_rows_selected, {
    row_idx <- input$tabel_literatur_id_view_rows_selected
    if (!is.null(row_idx) && length(row_idx) > 0) {
      df_id <- data_artikel %>% filter(grepl("indonesia", tolower(Kategori)))
      if (row_idx <= nrow(df_id)) {
        selected_article_id(df_id$No[row_idx])
      }
    }
  })
  
  observeEvent(input$tabel_literatur_en_view_rows_selected, {
    row_idx <- input$tabel_literatur_en_view_rows_selected
    if (!is.null(row_idx) && length(row_idx) > 0) {
      df_en <- data_artikel %>% filter(grepl("inggris", tolower(Kategori)))
      if (row_idx <= nrow(df_en)) {
        selected_article_id(df_en$No[row_idx])
      }
    }
  })
  
  # --- SPOTLIGHT PANEL: Detail Artikel Terpilih ---
  output$view_spotlight_artikel <- renderUI({
    is_id_lang <- (lang() == "id")
    id <- selected_article_id()
    item <- data_artikel %>% filter(No == id)
    if (nrow(item) == 0) item <- data_artikel[1, ]
    
    is_id_art <- grepl("indonesia", tolower(item$Kategori))
    badge_cls <- if (is_id_art) "badge-id" else "badge-en"
    scope_lbl <- if (is_id_art) {
      if (is_id_lang) "🇮🇩 Nasional (ID)" else "🇮🇩 National (ID)"
    } else {
      if (is_id_lang) "🇬🇧 Internasional (EN)" else "🇬🇧 International (EN)"
    }
    synthesis_txt <- if (is_id_lang) item$Intisari_Implikasi else item$Intisari_Implikasi_EN
    
    div(
      class = "article-spotlight-box",
      div(
        class = "article-spotlight-header",
        div(
          span(class = badge_cls, scope_lbl),
          h3(style = "margin: 8px 0 3px; font-weight: 800; color: #500724; font-size: 18px;", item$Judul_Artikel),
          p(style = "margin: 0; color: #7D5A6A; font-weight: 600; font-size: 13px;",
            paste(if (is_id_lang) "Penulis / Publikasi:" else "Author / Publication:", item$Penulis_Tahun))
        ),
        div(
          style = "text-align: right;",
          span(style = "font-size: 11.5px; font-weight: 700; color: #9D174D; background: #FCE7F3; border: 1px solid #FBCFE8; padding: 5px 12px; border-radius: 6px;",
               paste(if (is_id_lang) "Artikel #" else "Article #", item$No))
        )
      ),
      fluidRow(
        column(
          width = 4,
          div(
            style = "background: #FDF8FA; border-radius: 10px; padding: 14px; border: 1px solid #F3DCE7; margin-bottom: 10px;",
            div(style = "font-size: 11px; font-weight: 700; color: #7D5A6A; text-transform: uppercase; letter-spacing: 0.4px;",
                if (is_id_lang) "Desain & Metode Riset" else "Research Design & Method"),
            div(style = "font-size: 13px; font-weight: 700; color: #500724; margin-top: 4px;", item$Metode_Penelitian)
          )
        ),
        column(
          width = 4,
          div(
            style = "background: #FDF8FA; border-radius: 10px; padding: 14px; border: 1px solid #F3DCE7; margin-bottom: 10px;",
            div(style = "font-size: 11px; font-weight: 700; color: #7D5A6A; text-transform: uppercase; letter-spacing: 0.4px;",
                if (is_id_lang) "Ukuran & Karakteristik Sampel" else "Sample Size & Scope"),
            div(style = "font-size: 13px; font-weight: 700; color: #500724; margin-top: 4px;", item$Sampel_N)
          )
        ),
        column(
          width = 4,
          div(
            style = "background: #FDF8FA; border-radius: 10px; padding: 14px; border: 1px solid #F3DCE7; margin-bottom: 10px;",
            div(style = "font-size: 11px; font-weight: 700; color: #7D5A6A; text-transform: uppercase; letter-spacing: 0.4px;",
                if (is_id_lang) "Lokasi / Sumber Data" else "Location / Data Source"),
            div(style = "font-size: 13px; font-weight: 700; color: #500724; margin-top: 4px;", item$Lokasi_Sumber_Data)
          )
        )
      ),
      div(
        style = "margin-top: 10px; background: #FDF8FA; border: 1px solid #F3DCE7; border-left: 4px solid #BE185D; padding: 12px 18px; border-radius: 10px;",
        p(style = "margin: 0; font-size: 13px; color: #523A46; line-height: 1.55;",
          strong(if (is_id_lang) "Intisari & Relevansi Kebijakan Sampah Bahari: " else "Key Synthesis & Marine Waste Policy Relevance: ", style = "color: #500724;"),
          synthesis_txt)
      )
    )
  })
  
  # --- TAMPILAN DINAMIS ARTIKEL (BERDASARKAN OPSI PEMISAHAN) ---
  output$dynamic_artikel_presentation <- renderUI({
    is_id_lang <- (lang() == "id")
    mode <- input$mode_tampilan_artikel
    df <- data_artikel_filtered()
    
    if (nrow(df) == 0) {
      return(
        div(
          style = "text-align: center; padding: 50px 20px; background: #FFFFFF; border-radius: 14px; border: 1.5px dashed #FBCFE8; color: #9D6B82;",
          h4(if (is_id_lang) "Tidak ada artikel yang cocok dengan kombinasi filter Anda." else "No articles match your current filter selection."),
          p(if (is_id_lang) "Silakan ubah pilihan kategori, reset metode, atau bersihkan kotak pencarian." else "Please adjust your scope, methodology filter, or search keywords.")
        )
      )
    }
    
    if (mode == "tabs") {
      tabBox(
        id = "tabbox_pemisah_artikel",
        width = 12,
        title = span(style = "font-weight: 800; font-size: 15.5px; color: #500724;",
                     if (is_id_lang) "Format Pemisahan: Tab Riset Nasional vs Internasional" else "Separated View: National vs. International Studies"),
        
        tabPanel(
          title = span(style = "font-weight: 700;",
                       if (is_id_lang) "🇮🇩 Riset Nasional Indonesia (5 Artikel)" else "🇮🇩 Indonesian National Studies (5)"),
          value = "tab_art_id",
          div(
            style = "background: linear-gradient(135deg, #FFF1F2 0%, #FFFFFF 100%); border-left: 4px solid #E11D48; padding: 14px 18px; border-radius: 10px; margin: 10px 0 16px;",
            p(style = "margin: 0; font-size: 13px; color: #523A46;",
              strong(if (is_id_lang) "Fokus Riset Indonesia: " else "Indonesian Research Focus: "),
              if (is_id_lang) {
                "Data empiris timbulan sampah pesisir dan sungai dari KLHK, pemantauan sampah laut di Kawasan Timur Indonesia (KTI), Raja Ampat, dan Gili Trawangan."
              } else {
                "Empirical coastal and river waste data from KLHK, marine debris monitoring in Eastern Indonesia (KTI), Raja Ampat, and Gili Trawangan."
              })
          ),
          DTOutput("tabel_literatur_id_view")
        ),
        
        tabPanel(
          title = span(style = "font-weight: 700;",
                       if (is_id_lang) "🇬🇧 Riset Internasional Inggris (5 Jurnal)" else "🇬🇧 International English Journals (5)"),
          value = "tab_art_en",
          div(
            style = "background: linear-gradient(135deg, #FDF2F8 0%, #FFFFFF 100%); border-left: 4px solid #BE185D; padding: 14px 18px; border-radius: 10px; margin: 10px 0 16px;",
            p(style = "margin: 0; font-size: 13px; color: #523A46;",
              strong(if (is_id_lang) "Fokus Riset Internasional (Inggris): " else "International Research Focus: "),
              if (is_id_lang) {
                "Studi metodologis daya dukung lingkungan (Carrying Capacity), jejak karbon pulau wisata (LCA), dan pemodelan regresi multivariat dari Elsevier, Springer, dll."
              } else {
                "Methodological studies on environmental carrying capacity, island tourism carbon footprint (LCA), and multivariate modeling from Elsevier, Springer, etc."
              })
          ),
          DTOutput("tabel_literatur_en_view")
        )
      )
    } else if (mode == "cards") {
      sel_art_id <- selected_article_id()
      cards <- lapply(1:nrow(df), function(i) {
        row <- df[i, ]
        is_sel <- (row$No == sel_art_id)
        card_cls <- if (is_sel) "article-card selected" else "article-card"
        is_id_art <- grepl("indonesia", tolower(row$Kategori))
        badge_cls <- if (is_id_art) "badge-id" else "badge-en"
        scope_lbl <- if (is_id_art) {
          if (is_id_lang) "🇮🇩 Nasional" else "🇮🇩 National"
        } else {
          if (is_id_lang) "🇬🇧 Internasional" else "🇬🇧 International"
        }
        
        column(
          width = 4,
          div(
            class = card_cls,
            div(
              div(
                style = "display: flex; justify-content: space-between; align-items: center; margin-bottom: 8px;",
                span(class = badge_cls, scope_lbl),
                span(style = "font-size: 11px; font-weight: 700; color: #9D6B82;", paste0("#", row$No))
              ),
              div(class = "article-card-author", row$Penulis_Tahun),
              div(class = "article-card-title", row$Judul_Artikel),
              div(class = "article-card-method",
                  div(style = "font-size: 10px; font-weight: 700; color: #7D5A6A; text-transform: uppercase;",
                      if (is_id_lang) "Metodologi:" else "Methodology:"),
                  div(style = "font-weight: 700; color: #500724; margin-top: 2px;", row$Metode_Penelitian)
              ),
              div(style = "font-size: 11.5px; color: #7D5A6A; margin-bottom: 4px;",
                  strong(if (is_id_lang) "Sampel: " else "Sample: "), row$Sampel_N),
              div(style = "font-size: 11.5px; color: #7D5A6A;",
                  strong(if (is_id_lang) "Lokasi: " else "Location: "), row$Lokasi_Sumber_Data)
            ),
            div(
              style = "margin-top: 14px;",
              actionButton(
                inputId = paste0("btn_pilih_art_", row$No),
                label = if (is_sel) {
                  if (is_id_lang) "✓ Sedang Disorot" else "✓ Selected"
                } else {
                  if (is_id_lang) "Sorot Rincian Artikel" else "Inspect Article"
                },
                class = "dest-card-btn"
              )
            )
          )
        )
      })
      fluidRow(cards)
    } else if (mode == "table") {
      shinydashboard::box(
        width = 12,
        title = if (is_id_lang) "Audit Basis Data Literatur Riset (Lengkap)" else "Complete Research Literature Database Audit",
        status = "primary",
        DTOutput("tabel_artikel_all")
      )
    } else if (mode == "compare") {
      df_id <- df %>% filter(grepl("indonesia", tolower(Kategori)))
      df_en <- df %>% filter(grepl("inggris", tolower(Kategori)))
      
      fluidRow(
        column(
          width = 6,
          div(
            class = "comparison-col-id",
            div(
              style = "display: flex; justify-content: space-between; align-items: center; margin-bottom: 12px; border-bottom: 1px solid #F3DCE7; padding-bottom: 10px;",
              h4(style = "margin: 0; font-weight: 700; color: #BE123C; font-size: 15.5px;",
                 if (is_id_lang) "🇮🇩 Riset Nasional Indonesia" else "🇮🇩 Indonesian National Studies"),
              span(style = "background: #FFF1F2; color: #BE123C; border: 1px solid #FECDD3; padding: 3px 10px; border-radius: 6px; font-weight: 700; font-size: 11px;",
                   paste(nrow(df_id), if (is_id_lang) "Publikasi" else "Publications"))
            ),
            p(style = "font-size: 12.5px; color: #7D5A6A;",
              if (is_id_lang) "Fokus utama: Audit timbulan sampah riil di pulau wisata, DAS sungai, dan regulasi pemerintah." else "Primary focus: Empirical waste audits across tourist islands, river basins, and national regulations."),
            lapply(seq_len(nrow(df_id)), function(j) {
              it <- df_id[j, ]
              div(
                style = "background: #FDF8FA; border-radius: 10px; padding: 14px; margin-bottom: 10px; border: 1px solid #F3DCE7;",
                div(style = "display: flex; justify-content: space-between; font-size: 11px; font-weight: 700; color: #BE123C;",
                    span(it$Penulis_Tahun),
                    actionLink(paste0("btn_pilih_art_", it$No), if (is_id_lang) "Sorot Detail" else "Inspect", style = "font-weight: 700; color: #BE185D;")
                ),
                div(style = "font-weight: 700; font-size: 13px; color: #500724; margin: 4px 0;", it$Judul_Artikel),
                div(style = "font-size: 11.5px; color: #523A46;", paste(if (is_id_lang) "Metode:" else "Method:", it$Metode_Penelitian)),
                div(style = "font-size: 11.5px; color: #7D5A6A;", paste(if (is_id_lang) "Sampel:" else "Sample:", it$Sampel_N))
              )
            })
          )
        ),
        column(
          width = 6,
          div(
            class = "comparison-col-en",
            div(
              style = "display: flex; justify-content: space-between; align-items: center; margin-bottom: 12px; border-bottom: 1px solid #F3DCE7; padding-bottom: 10px;",
              h4(style = "margin: 0; font-weight: 700; color: #831843; font-size: 15.5px;",
                 if (is_id_lang) "🇬🇧 Riset Internasional Inggris" else "🇬🇧 International English Journals"),
              span(style = "background: #FDF2F8; color: #831843; border: 1px solid #FBCFE8; padding: 3px 10px; border-radius: 6px; font-weight: 700; font-size: 11px;",
                   paste(nrow(df_en), if (is_id_lang) "Jurnal" else "Journals"))
            ),
            p(style = "font-size: 12.5px; color: #7D5A6A;",
              if (is_id_lang) "Fokus utama: Pemodelan matematis daya dukung lingkungan (Carrying Capacity) dan analisis multivariat." else "Primary focus: Mathematical modeling of carrying capacity, LCA, and multivariate tourism analytics."),
            lapply(seq_len(nrow(df_en)), function(k) {
              it <- df_en[k, ]
              div(
                style = "background: #FDF8FA; border-radius: 10px; padding: 14px; margin-bottom: 10px; border: 1px solid #F3DCE7;",
                div(style = "display: flex; justify-content: space-between; font-size: 11px; font-weight: 700; color: #831843;",
                    span(it$Penulis_Tahun),
                    actionLink(paste0("btn_pilih_art_", it$No), if (is_id_lang) "Sorot Detail" else "Inspect", style = "font-weight: 700; color: #BE185D;")
                ),
                div(style = "font-weight: 700; font-size: 13px; color: #500724; margin: 4px 0;", it$Judul_Artikel),
                div(style = "font-size: 11.5px; color: #523A46;", paste(if (is_id_lang) "Metode:" else "Method:", it$Metode_Penelitian)),
                div(style = "font-size: 11.5px; color: #7D5A6A;", paste(if (is_id_lang) "Sampel:" else "Sample:", it$Sampel_N))
              )
            })
          )
        )
      )
    }
  })
  
  # Tabel Artikel: Mode Semua Tabel
  output$tabel_artikel_all <- renderDT({
    is_id_lang <- (lang() == "id")
    col_names <- if (is_id_lang) {
      c("No", "Kategori", "Penulis & Tahun", "Judul Artikel", "Metode Penelitian", "Sampel", "Lokasi")
    } else {
      c("No", "Scope", "Author & Year", "Article Title", "Methodology", "Sample", "Location")
    }
    datatable(
      data_artikel_filtered() %>% select(No, Bendera, Penulis_Tahun, Judul_Artikel, Metode_Penelitian, Sampel_N, Lokasi_Sumber_Data),
      colnames = col_names,
      selection = "single",
      rownames = FALSE,
      options = list(
        pageLength = 6,
        scrollX = TRUE,
        dom = "tp"
      )
    )
  })
  
  # Tabel Artikel: Khusus Tab Indonesia
  output$tabel_literatur_id_view <- renderDT({
    is_id_lang <- (lang() == "id")
    col_names <- if (is_id_lang) {
      c("No", "Penulis & Tahun", "Judul Artikel", "Metode Penelitian", "Sampel", "Lokasi")
    } else {
      c("No", "Author & Year", "Article Title", "Methodology", "Sample", "Location")
    }
    df_id <- data_artikel %>% filter(grepl("indonesia", tolower(Kategori)))
    datatable(
      df_id %>% select(No, Penulis_Tahun, Judul_Artikel, Metode_Penelitian, Sampel_N, Lokasi_Sumber_Data),
      colnames = col_names,
      selection = "single",
      rownames = FALSE,
      options = list(
        pageLength = 5,
        scrollX = TRUE,
        dom = "tp"
      )
    )
  })
  
  # Tabel Artikel: Khusus Tab Inggris
  output$tabel_literatur_en_view <- renderDT({
    is_id_lang <- (lang() == "id")
    col_names <- if (is_id_lang) {
      c("No", "Penulis & Tahun", "Judul Artikel", "Metode Penelitian", "Sampel", "Lokasi")
    } else {
      c("No", "Author & Year", "Article Title", "Methodology", "Sample", "Location")
    }
    df_en <- data_artikel %>% filter(grepl("inggris", tolower(Kategori)))
    datatable(
      df_en %>% select(No, Penulis_Tahun, Judul_Artikel, Metode_Penelitian, Sampel_N, Lokasi_Sumber_Data),
      colnames = col_names,
      selection = "single",
      rownames = FALSE,
      options = list(
        pageLength = 5,
        scrollX = TRUE,
        dom = "tp"
      )
    )
  })
  
  # Download Handler Artikel Terfilter
  output$btn_download_artikel <- downloadHandler(
    filename = function() {
      paste0("Literature_Review_Kelompok6_", Sys.Date(), ".csv")
    },
    content = function(file) {
      write.csv(data_artikel_filtered(), file, row.names = FALSE)
    }
  )
  
  # ----------------------------------------------------------------------------
  # TAB 2: VISUALISASI EXECUTIVE ROSE PINK
  # ----------------------------------------------------------------------------
  output$plot_donut_kategori <- renderPlotly({
    df_cat <- data_destinasi %>% count(Kategori_Wisata)
    rose_palette <- c('#831843', '#9D174D', '#BE185D', '#DB2777', '#EC4899', '#F472B6', '#E11D48', '#A21CAF', '#FB7185', '#F9A8D4')
    
    plot_ly(df_cat, labels = ~Kategori_Wisata, values = ~n, type = 'pie',
            hole = 0.58,
            marker = list(colors = rose_palette, line = list(color = '#FFFFFF', width = 2)),
            textinfo = 'percent',
            hoverinfo = 'label+value+percent') %>%
      layout(
        paper_bgcolor = 'rgba(0,0,0,0)',
        plot_bgcolor = 'rgba(0,0,0,0)',
        font = list(family = "Plus Jakarta Sans, Inter, sans-serif", color = "#500724"),
        showlegend = TRUE,
        legend = list(orientation = "h", x = 0, y = -0.18, font = list(size = 11)),
        margin = list(l = 15, r = 15, t = 15, b = 25)
      )
  })
  
  output$plot_bar_sampah <- renderPlotly({
    is_id_lang <- (lang() == "id")
    df_sort <- data_destinasi %>% arrange(Volume_Sampah_Ton)
    
    plot_ly(df_sort, x = ~Volume_Sampah_Ton, y = ~reorder(Nama_Destinasi, Volume_Sampah_Ton), 
            type = 'bar', orientation = 'h',
            marker = list(
              color = ~Volume_Sampah_Ton,
              colorscale = list(c(0, '#FBCFE8'), c(0.5, '#DB2777'), c(1, '#831843')),
              showscale = FALSE
            )) %>%
      layout(
        paper_bgcolor = 'rgba(0,0,0,0)',
        plot_bgcolor = 'rgba(0,0,0,0)',
        font = list(family = "Plus Jakarta Sans, Inter, sans-serif", color = "#500724"),
        xaxis = list(title = if (is_id_lang) "Volume Sampah (Ton/Tahun)" else "Waste Volume (Tons/Year)", gridcolor = "#FCE7F3", zerolinecolor = "#FBCFE8"),
        yaxis = list(title = "", gridcolor = "#FDF2F8"),
        margin = list(l = 160, r = 20, t = 15, b = 45)
      )
  })
  
  output$plot_hist_wisatawan <- renderPlotly({
    is_id_lang <- (lang() == "id")
    p <- ggplot(data_destinasi, aes(x = Wisatawan_Ribu_Jiwa)) +
      geom_histogram(fill = "#DB2777", color = "#831843", bins = 6, alpha = 0.88) +
      theme_minimal() +
      labs(
        x = if (is_id_lang) "Wisatawan (Ribu Jiwa)" else "Tourists (Thousands)",
        y = if (is_id_lang) "Frekuensi Kawasan" else "Destination Count"
      ) +
      theme(
        text = element_text(family = "sans", color = "#500724"),
        panel.grid.minor = element_blank(),
        panel.grid.major = element_line(color = "#FCE7F3"),
        plot.background = element_rect(fill = "transparent", color = NA),
        panel.background = element_rect(fill = "transparent", color = NA)
      )
    ggplotly(p) %>%
      layout(paper_bgcolor = 'rgba(0,0,0,0)', plot_bgcolor = 'rgba(0,0,0,0)')
  })
  
  output$plot_bubble_sarana <- renderPlotly({
    is_id_lang <- (lang() == "id")
    p <- ggplot(data_destinasi, aes(x = Jumlah_Hotel_Resto, y = Wisatawan_Ribu_Jiwa, 
                                    size = Volume_Sampah_Ton, text = Nama_Destinasi)) +
      geom_point(color = "#9D174D", fill = "#EC4899", alpha = 0.78) +
      theme_minimal() +
      labs(
        x = if (is_id_lang) "Jumlah Hotel & Restoran" else "Hotels & Restaurants Count",
        y = if (is_id_lang) "Wisatawan (Ribu Jiwa)" else "Tourists (Thousands)",
        size = if (is_id_lang) "Sampah (Ton)" else "Waste (Tons)"
      ) +
      theme(
        text = element_text(family = "sans", color = "#500724"),
        panel.grid.minor = element_blank(),
        panel.grid.major = element_line(color = "#FCE7F3"),
        plot.background = element_rect(fill = "transparent", color = NA),
        panel.background = element_rect(fill = "transparent", color = NA)
      )
    ggplotly(p, tooltip = c("text", "x", "y", "size")) %>%
      layout(paper_bgcolor = 'rgba(0,0,0,0)', plot_bgcolor = 'rgba(0,0,0,0)')
  })
  
  # ----------------------------------------------------------------------------
  # TAB 3: MODEL REGRESI & SIMULATOR
  # ----------------------------------------------------------------------------
  output$plot_regresi_interaktif <- renderPlotly({
    is_id_lang <- (lang() == "id")
    p <- ggplot(data_destinasi, aes(x = Volume_Sampah_Ton, y = Wisatawan_Ribu_Jiwa)) +
      geom_point(color = "#831843", size = 3.5, alpha = 0.9) +
      geom_smooth(method = "lm", color = "#BE185D", fill = "#FCE7F3", se = TRUE) +
      theme_minimal() +
      labs(
        x = if (is_id_lang) "Volume Beban Sampah (Ton/Tahun)" else "Waste Load Volume (Tons/Year)",
        y = if (is_id_lang) "Kunjungan Wisatawan (Ribu Jiwa/Tahun)" else "Tourist Arrivals (Thousands/Year)"
      ) +
      theme(
        text = element_text(family = "sans", color = "#500724"),
        panel.grid.minor = element_blank(),
        panel.grid.major = element_line(color = "#FCE7F3"),
        plot.background = element_rect(fill = "transparent", color = NA),
        panel.background = element_rect(fill = "transparent", color = NA)
      )
    ggplotly(p) %>%
      layout(paper_bgcolor = 'rgba(0,0,0,0)', plot_bgcolor = 'rgba(0,0,0,0)')
  })
  
  output$txt_prediksi_wisatawan <- renderText({
    is_id_lang <- (lang() == "id")
    pred <- predict(fit_model, newdata = data.frame(Volume_Sampah_Ton = input$slider_simulasi_sampah))
    paste(round(pred, 1), if (is_id_lang) "Ribu Jiwa" else "Thousand Visitors")
  })
  
  output$badge_kondisi_prediksi <- renderUI({
    is_id_lang <- (lang() == "id")
    pred <- predict(fit_model, newdata = data.frame(Volume_Sampah_Ton = input$slider_simulasi_sampah))
    if (pred < 35) {
      div(class = "badge-terkendali",
          if (is_id_lang) "Skala Pengunjung Rendah (Ekowisata Terjaga)" else "Low Visitor Load (Eco-Tourism Preserved)")
    } else if (pred <= 65) {
      div(class = "badge-moderat",
          if (is_id_lang) "Skala Pengunjung Menengah (Butuh Bank Sampah)" else "Moderate Visitor Load (Requires Waste Bank)")
    } else {
      div(class = "badge-kritis",
          if (is_id_lang) "Skala Pengunjung Tinggi (Risiko Timbulan Sampah Ekstrem!)" else "High Visitor Load (Extreme Marine Waste Risk!)")
    }
  })
  
  output$summary_model_text <- renderPrint({
    is_id_lang <- (lang() == "id")
    s <- summary(fit_model)
    if (is_id_lang) {
      cat("PERSAMAAN REGRESI LINIER:\n")
      cat("Wisatawan =", round(coef(fit_model)[1], 2), "+ (", round(coef(fit_model)[2], 2), "* Volume_Sampah)\n\n")
      cat("• R-Squared (R²)     :", round(s$r.squared, 4), "\n")
      cat("• Adjusted R²        :", round(s$adj.r.squared, 4), "\n")
      cat("• P-Value Koefisien  :", format.pval(s$coefficients[2, 4], digits = 4), "\n")
      cat("• Standar Error      :", round(s$sigma, 2), "\n")
    } else {
      cat("LINEAR REGRESSION EQUATION:\n")
      cat("Tourists =", round(coef(fit_model)[1], 2), "+ (", round(coef(fit_model)[2], 2), "* Waste_Volume)\n\n")
      cat("• R-Squared (R²)     :", round(s$r.squared, 4), "\n")
      cat("• Adjusted R²        :", round(s$adj.r.squared, 4), "\n")
      cat("• Coefficient P-Val  :", format.pval(s$coefficients[2, 4], digits = 4), "\n")
      cat("• Residual Std Error :", round(s$sigma, 2), "\n")
    }
  })
}

# ==============================================================================
# 4. RUN SHINY APPLICATION
# ==============================================================================
shinyApp(ui = ui, server = server)
