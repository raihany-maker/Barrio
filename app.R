# =============================================================================
#  DASHBOARD: Impact Analysis of Airbnb, Tourism Gentrification, and Housing
#             Crisis in Barcelona & Comparison Cities
#             (Synthesis of 10 Academic Journals)
#
#  Packages: shiny, bs4Dash, plotly, DT, dplyr, tidyr, scales
# =============================================================================

if (dir.exists("R_libs")) .libPaths(c("R_libs", .libPaths()))
library(shiny)
library(bs4Dash)
library(plotly)
library(DT)
library(dplyr)
library(tidyr)
library(scales)
if (requireNamespace("shinycssloaders", quietly = TRUE)) {
  library(shinycssloaders)
}

# -----------------------------------------------------------------------------
# 0. HELPER: Flexible CSV reader (main folder OR data/ subfolder)
# -----------------------------------------------------------------------------
read_csv_flex <- function(file_name) {
  paths <- c(file_name, file.path("data", file_name))
  for (p in paths) {
    if (file.exists(p)) return(read.csv(p, stringsAsFactors = FALSE, check.names = FALSE))
  }
  stop(paste("File not found:", file_name))
}

# -----------------------------------------------------------------------------
# 1. LOAD DATA
# -----------------------------------------------------------------------------
df01 <- read_csv_flex("01_perbandingan_amsterdam_barcelona_panel.csv")
df02 <- read_csv_flex("02_perbandingan_airbnb_kota_global_2015.csv")
df03 <- read_csv_flex("03_statistik_bsa_barcelona_2012_2016.csv")
df04 <- read_csv_flex("04_estimasi_dampak_ekonometrika_airbnb.csv")
df05 <- read_csv_flex("05_tren_penggusuran_spanyol_2013_2018.csv")
df06 <- read_csv_flex("06_krisis_hunian_dan_intervensi_barcelona.csv")
df07 <- read_csv_flex("07_gentrifikasi_barri_gotic_dan_zonasi_barcelona.csv")
df08 <- read_csv_flex("08_performa_sektor_hotel_barcelona_2008_2013.csv")
df09 <- read_csv_flex("09_kerentanan_sosial_51_census_tracts_seville.csv")
df10 <- read_csv_flex("10_ekonomi_kolaboratif_dan_pariwisata_etis.csv")

# List of all CSV files for Tab 5 (internal values = exact filenames)
all_csv_files <- c(
  "01 - Amsterdam vs Barcelona Panel Comparison"       = "01_perbandingan_amsterdam_barcelona_panel.csv",
  "02 - Global City Airbnb Comparison 2015"             = "02_perbandingan_airbnb_kota_global_2015.csv",
  "03 - Barcelona BSA Statistics 2012-2016"             = "03_statistik_bsa_barcelona_2012_2016.csv",
  "04 - Econometric Impact Estimation of Airbnb"        = "04_estimasi_dampak_ekonometrika_airbnb.csv",
  "05 - Spain Eviction Trends 2013-2018"                = "05_tren_penggusuran_spanyol_2013_2018.csv",
  "06 - Housing Crisis & Barcelona Interventions"       = "06_krisis_hunian_dan_intervensi_barcelona.csv",
  "07 - Barri Gotic Gentrification & Barcelona Zoning"  = "07_gentrifikasi_barri_gotic_dan_zonasi_barcelona.csv",
  "08 - Barcelona Hotel Sector Performance 2008-2013"   = "08_performa_sektor_hotel_barcelona_2008_2013.csv",
  "09 - Social Vulnerability 51 Census Tracts Seville"  = "09_kerentanan_sosial_51_census_tracts_seville.csv",
  "10 - Collaborative Economy & Ethical Tourism"        = "10_ekonomi_kolaboratif_dan_pariwisata_etis.csv"
)

all_csv_files_id <- c(
  "01 - Perbandingan Panel Amsterdam vs Barcelona"       = "01_perbandingan_amsterdam_barcelona_panel.csv",
  "02 - Perbandingan Airbnb Kota Global 2015"            = "02_perbandingan_airbnb_kota_global_2015.csv",
  "03 - Statistik BSA Barcelona 2012-2016"               = "03_statistik_bsa_barcelona_2012_2016.csv",
  "04 - Estimasi Dampak Ekonometrika Airbnb"             = "04_estimasi_dampak_ekonometrika_airbnb.csv",
  "05 - Tren Penggusuran Spanyol 2013-2018"              = "05_tren_penggusuran_spanyol_2013_2018.csv",
  "06 - Krisis Hunian & Intervensi Barcelona"            = "06_krisis_hunian_dan_intervensi_barcelona.csv",
  "07 - Gentrifikasi Barri G\u00F2tic & Zonasi Barcelona" = "07_gentrifikasi_barri_gotic_dan_zonasi_barcelona.csv",
  "08 - Performa Sektor Hotel Barcelona 2008-2013"       = "08_performa_sektor_hotel_barcelona_2008_2013.csv",
  "09 - Kerentanan Sosial 51 Census Tracts Seville"      = "09_kerentanan_sosial_51_census_tracts_seville.csv",
  "10 - Ekonomi Kolaboratif & Pariwisata Etis"           = "10_ekonomi_kolaboratif_dan_pariwisata_etis.csv"
)

# -----------------------------------------------------------------------------
# 2. COLOR PALETTE & THEME — Soft Sakura Pastel Edition
# -----------------------------------------------------------------------------
clr_navy    <- "#5c4a72"
clr_indigo  <- "#7b68a0"
clr_azure   <- "#9b8ec4"
clr_gold    <- "#f2c4a0"
clr_amber   <- "#f9d9b8"
clr_emerald <- "#7ec8b8"
clr_violet  <- "#b8a0d4"
clr_rose    <- "#f4a0aa"
clr_sky     <- "#a0d4f4"
clr_butter  <- "#f7e9a0"
clr_light   <- "#fdf8f5"
clr_white   <- "#ffffff"
clr_sidebar <- "#ffffff"
clr_txt     <- "#3d3450"
clr_txt_muted <- "#8b7fa8"
clr_coral  <- clr_rose
clr_teal   <- clr_emerald
clr_sage   <- "#a8dfd4"

# -----------------------------------------------------------------------------
# 2b. CREATIVE UI & MULTILANGUAGE HELPERS
# -----------------------------------------------------------------------------
i18n_text <- function(en, id) {
  tags$span(class = "i18n", `data-en` = en, `data-id` = id, en)
}

make_menu_icon <- function(emoji, bg_gradient) {
  tags$i(
    emoji,
    class = "nav-icon custom-sidebar-icon",
    style = paste0(
      "font-style: normal !important; font-size: 15px !important; margin-right: 10px; ",
      "display: inline-flex !important; align-items: center !important; justify-content: center !important; ",
      "width: 32px !important; height: 32px !important; min-width: 32px !important; border-radius: 10px !important; ",
      "background: ", bg_gradient, " !important; ",
      "box-shadow: 0 3px 10px rgba(92, 74, 114, 0.12) !important; ",
      "border: 1px solid rgba(255,255,255,0.7) !important; ",
      "transition: transform 0.25s ease, box-shadow 0.25s ease !important;"
    )
  )
}

card_title_custom <- function(emoji, en_title, id_title = NULL, en_tip = NULL, id_tip = NULL, show_read_more = FALSE) {
  if (is.null(id_title)) id_title <- en_title
  tip_el <- if (!is.null(en_tip)) {
    if (is.null(id_tip)) id_tip <- en_tip
    tags$span(
      class = "card-info-tooltip i18n-tip",
      `data-toggle` = "tooltip",
      `data-placement` = "left",
      `data-html` = "true",
      `data-en-tip` = en_tip,
      `data-id-tip` = id_tip,
      title = en_tip,
      icon("circle-info")
    )
  }
  readmore_el <- if (isTRUE(show_read_more)) {
    tags$span(
      class = "home-readmore-badge",
      tags$span(class = "readmore-when-collapsed", i18n_text("Read more", "Baca selengkapnya")),
      tags$span(class = "readmore-when-expanded",  i18n_text("Collapse", "Tutup"))
    )
  }
  tags$span(
    style = "display: inline-flex; align-items: center; justify-content: space-between; width: 100%; gap: 8px;",
    tags$span(
      style = "display: inline-flex; align-items: center;",
      tags$span(
        emoji,
        class = "card-header-badge",
        style = paste0(
          "display: inline-flex !important; align-items: center !important; justify-content: center !important; ",
          "width: 32px !important; height: 32px !important; border-radius: 10px !important; ",
          "background: rgba(255, 255, 255, 0.28) !important; backdrop-filter: blur(4px) !important; ",
          "box-shadow: 0 2px 8px rgba(0,0,0,0.12) !important; margin-right: 10px !important; ",
          "font-size: 16px !important; border: 1px solid rgba(255,255,255,0.4) !important; ",
          "vertical-align: middle !important; flex-shrink: 0 !important;"
        )
      ),
      tags$span(class = "i18n", `data-en` = en_title, `data-id` = id_title, style = "vertical-align: middle;", en_title)
    ),
    readmore_el,
    tip_el
  )
}

# -----------------------------------------------------------------------------
# 3. CUSTOM CSS — Soft Sakura Pastel Edition
# -----------------------------------------------------------------------------
custom_css <- tags$style(HTML("
  /* =========================================================
     GLOBAL & TYPOGRAPHY
  ========================================================= */
  @import url('https://fonts.googleapis.com/css2?family=Poppins:wght@300;400;500;600;700;800&display=swap');

  *:not(.fa):not(.fas):not(.far):not(.fab):not(.fa-solid):not(.fa-regular):not(.fa-brands):not([class*='fa-']):not(.glyphicon), body {
    font-family: 'Poppins', 'Segoe UI', Arial, sans-serif !important;
    -webkit-font-smoothing: antialiased;
  }

  html, body, .wrapper {
    overflow-x: hidden !important;
    max-width: 100vw !important;
  }

  body {
    background: linear-gradient(145deg, #fdf8f5 0%, #faf5fc 40%, #f5f8fd 100%) !important;
    min-height: 100vh;
  }

  /* =========================================================
     SIDEBAR — Glassmorphism with Pastel Gradient & Decorations
  ========================================================= */
  .main-sidebar {
    background: linear-gradient(180deg, #ffffff 0%, #f8f4ff 40%, #f5f0ff 70%, #fdf8f5 100%) !important;
    box-shadow: 4px 0 30px rgba(92,74,114,0.12) !important;
    border-right: 2px solid transparent !important;
    border-image: linear-gradient(180deg, #e8dff5, #f2c4a0, #a0d4f4) 1 !important;
    position: relative;
  }

  @media (min-width: 768px) {
    .main-sidebar {
      width: 275px;
    }
    body:not(.sidebar-collapse) .content-wrapper,
    body:not(.sidebar-collapse) .main-header,
    body:not(.sidebar-collapse) .main-footer {
      margin-left: 275px !important;
    }
    body.sidebar-collapse .main-sidebar:not(:hover) {
      width: 4.6rem !important;
    }
    body.sidebar-collapse .main-sidebar:hover {
      width: 275px !important;
    }
  }

  @media (max-width: 767.98px) {
    .content-wrapper,
    .main-header,
    .main-footer {
      margin-left: 0 !important;
    }
    .main-sidebar {
      width: 275px !important;
      position: fixed !important;
      top: 0;
      bottom: 0;
      z-index: 1038 !important;
    }
    body:not(.sidebar-open) .main-sidebar {
      margin-left: -275px !important;
    }
    body.sidebar-open .main-sidebar {
      margin-left: 0 !important;
      box-shadow: 6px 0 32px rgba(92,74,114,0.28) !important;
    }
  }

  .main-sidebar::before {
    content: '';
    position: absolute;
    top: 0;
    left: 0;
    right: 0;
    bottom: 0;
    background:
      radial-gradient(circle at 20% 85%, rgba(244,160,170,0.08) 0%, transparent 50%),
      radial-gradient(circle at 80% 20%, rgba(160,212,244,0.08) 0%, transparent 50%),
      radial-gradient(circle at 50% 50%, rgba(155,142,196,0.05) 0%, transparent 70%);
    pointer-events: none;
    z-index: 0;
  }

  /* Logo / Brand — Fancy glassmorphism banner */
  .brand-link {
    background: linear-gradient(135deg, #7b68a0 0%, #9b8ec4 50%, #b8a0d4 100%) !important;
    border-bottom: none !important;
    padding: 18px 18px !important;
    position: relative;
    overflow: hidden;
  }

  .brand-link::before {
    content: '';
    position: absolute;
    top: -50%;
    left: -50%;
    width: 200%;
    height: 200%;
    background: radial-gradient(circle, rgba(255,255,255,0.15) 0%, transparent 60%);
    animation: shimmer 4s ease-in-out infinite;
    pointer-events: none;
  }

  @keyframes shimmer {
    0%, 100% { transform: translateX(-30%) translateY(-30%); opacity: 0.5; }
    50% { transform: translateX(30%) translateY(30%); opacity: 1; }
  }

  .brand-link .brand-text {
    color: #ffffff !important;
    font-weight: 800 !important;
    font-size: 15px !important;
    letter-spacing: 0.5px;
    text-shadow: 0 1px 3px rgba(0,0,0,0.15);
    position: relative;
    z-index: 1;
  }

  .brand-link .brand-image {
    filter: brightness(10) !important;
  }

  /* ---- Menu items — Pill cards with icons & micro-animations ---- */
  .nav-sidebar .nav-item {
    width: 100%;
  }

  .sidebar-menu > li > a,
  .nav-sidebar .nav-link {
    color: #5c4a72 !important;
    font-size: 12.5px !important;
    font-weight: 600 !important;
    border-radius: 14px !important;
    margin: 4px 10px !important;
    padding: 10px 14px !important;
    width: auto !important;
    display: flex !important;
    align-items: center !important;
    justify-content: space-between !important;
    white-space: normal !important;
    line-height: 1.25 !important;
    transition: all 0.3s cubic-bezier(0.4, 0, 0.2, 1) !important;
    background: rgba(255,255,255,0.65) !important;
    backdrop-filter: blur(8px) !important;
    -webkit-backdrop-filter: blur(8px) !important;
    border: 1px solid rgba(232,223,245,0.6) !important;
    box-shadow: 0 1px 4px rgba(92,74,114,0.05) !important;
    position: relative;
    z-index: 1;
  }

  .nav-sidebar .nav-link > p {
    display: flex !important;
    align-items: center !important;
    justify-content: space-between !important;
    flex: 1 1 auto !important;
    min-width: 0 !important;
    margin: 0 !important;
    white-space: normal !important;
    line-height: 1.25 !important;
    gap: 6px !important;
  }

  .nav-sidebar .nav-link > p .right.badge,
  .nav-sidebar .nav-link > p .badge {
    position: static !important;
    flex-shrink: 0 !important;
    margin-left: auto !important;
  }

  /* Active item — Vibrant gradient pill with glow */
  .sidebar-menu > li.active > a,
  .nav-sidebar .nav-link.active {
    color: #ffffff !important;
    background: linear-gradient(135deg, #9b8ec4 0%, #7b68a0 50%, #5c4a72 100%) !important;
    box-shadow: 0 4px 18px rgba(123,104,160,0.4), 0 0 0 1px rgba(155,142,196,0.3) !important;
    font-weight: 700 !important;
    border: none !important;
    border-left: none !important;
    transform: scale(1.02);
    text-shadow: 0 1px 2px rgba(0,0,0,0.1);
  }

  /* Hover — Lift + subtle gradient */
  .sidebar-menu > li > a:hover,
  .nav-sidebar .nav-link:hover {
    color: #5c4a72 !important;
    background: linear-gradient(135deg, rgba(200,189,224,0.3) 0%, rgba(168,223,212,0.25) 100%) !important;
    transform: translateX(4px) scale(1.01);
    box-shadow: 0 3px 12px rgba(92,74,114,0.12) !important;
    border-color: rgba(155,142,196,0.4) !important;
  }

  /* Icon — Gradient circle background */
  .sidebar-menu > li > a > .nav-icon {
    color: #9b8ec4 !important;
    font-size: 15px !important;
    width: 28px !important;
    height: 28px !important;
    display: inline-flex !important;
    align-items: center;
    justify-content: center;
    border-radius: 8px;
    background: linear-gradient(135deg, rgba(155,142,196,0.12), rgba(168,223,212,0.1));
    margin-right: 4px;
    transition: all 0.3s ease;
  }

  .sidebar-menu > li.active > a > .nav-icon,
  .nav-sidebar .nav-link.active > .nav-icon {
    color: #ffffff !important;
    background: rgba(255,255,255,0.2) !important;
    box-shadow: 0 2px 8px rgba(0,0,0,0.1);
  }

  .sidebar-menu > li > a:hover > .nav-icon,
  .nav-sidebar .nav-link:hover > .nav-icon {
    background: linear-gradient(135deg, rgba(155,142,196,0.25), rgba(168,223,212,0.2));
    transform: rotate(-5deg) scale(1.1);
  }

  /* ---- Collapsed Sidebar State ---- */
  body.sidebar-collapse .main-sidebar:not(:hover) .nav-sidebar .nav-item {
    width: 100% !important;
    display: block !important;
  }

  body.sidebar-collapse .main-sidebar:not(:hover) .nav-sidebar .nav-link {
    justify-content: center !important;
    padding: 0.65rem 0 !important;
    margin: 4px 8px !important;
    width: auto !important;
    min-width: 0 !important;
  }

  body.sidebar-collapse .main-sidebar:not(:hover) .nav-sidebar .nav-link:hover {
    transform: scale(1.03) !important;
  }

  body.sidebar-collapse .main-sidebar:not(:hover) .nav-sidebar .nav-link > .nav-icon,
  body.sidebar-collapse .main-sidebar:not(:hover) .nav-sidebar .nav-link > .custom-sidebar-icon {
    margin-right: 0 !important;
  }

  body.sidebar-collapse .main-sidebar:not(:hover) .nav-sidebar .nav-link > p {
    display: none !important;
  }

  body.sidebar-collapse .main-sidebar:not(:hover) .hide-on-collapse {
    display: none !important;
  }

  /* Empirical Baseline vs Projected Market Sizing Badges */
  .badge-empirical {
    display: inline-flex;
    align-items: center;
    gap: 4px;
    background: linear-gradient(135deg, #e8f8f5 0%, #d1f2eb 100%);
    color: #0e6251;
    border: 1px solid #a3e4d7;
    border-radius: 6px;
    padding: 2.5px 7px;
    font-size: 10px;
    font-weight: 700;
    letter-spacing: 0.3px;
    margin: 2px 4px 2px 0;
    vertical-align: middle;
  }

  .badge-projected {
    display: inline-flex;
    align-items: center;
    gap: 4px;
    background: linear-gradient(135deg, #fef5e7 0%, #fae5d3 100%);
    color: #7e5109;
    border: 1px solid #f8c471;
    border-radius: 6px;
    padding: 2.5px 7px;
    font-size: 10px;
    font-weight: 700;
    letter-spacing: 0.3px;
    margin: 2px 4px 2px 0;
    vertical-align: middle;
  }

  /* Responsive Laptop & Screen Size Title Wrapping */
  .card-header {
    white-space: normal !important;
    word-break: break-word !important;
  }

  .card-title {
    font-size: 13.5px !important;
    font-weight: 700 !important;
    line-height: 1.35 !important;
    white-space: normal !important;
    word-break: break-word !important;
  }

  @media (max-width: 1440px) {
    .card-header {
      padding: 11px 16px !important;
      font-size: 12.8px !important;
    }
    .card-title {
      font-size: 12.8px !important;
    }
    .card-header-badge {
      width: 28px !important;
      height: 28px !important;
      font-size: 14px !important;
      margin-right: 8px !important;
    }
    .small-box .inner h3 {
      font-size: 1.8rem !important;
    }
    .small-box .inner p {
      font-size: 11.5px !important;
      line-height: 1.3 !important;
      min-height: 32px !important;
    }
    .small-box-footer {
      font-size: 10.5px !important;
      padding: 5px 10px !important;
    }
  }

  /* Badges — Animated pulse glow */
  .badge.bg-danger, .right.badge-danger {
    background: linear-gradient(135deg, #f4a0aa, #f7bec4) !important;
    color: #6b2a35 !important;
    border-radius: 20px !important;
    font-size: 9px !important;
    padding: 3px 9px !important;
    font-weight: 800 !important;
    letter-spacing: 0.8px;
    box-shadow: 0 2px 8px rgba(244,160,170,0.5) !important;
    animation: badge-pulse 2s ease-in-out infinite;
    text-transform: uppercase;
  }

  @keyframes badge-pulse {
    0%, 100% { box-shadow: 0 2px 8px rgba(244,160,170,0.4); }
    50% { box-shadow: 0 2px 16px rgba(244,160,170,0.7), 0 0 20px rgba(244,160,170,0.3); }
  }

  .sidebar-custom-meta {
    padding: 10px 18px;
    color: #a898bf;
    font-size: 11px;
    line-height: 1.8;
  }

  /* =========================================================
     NAVBAR TOP — Gradient glass bar with decorative elements
  ========================================================= */
  .main-header .navbar {
    background: linear-gradient(135deg, #ffffff 0%, #f8f5ff 50%, #fdf8f5 100%) !important;
    border-bottom: 3px solid transparent !important;
    border-image: linear-gradient(90deg, #9b8ec4, #f4a0aa, #7ec8b8, #f2c4a0, #9b8ec4) 1 !important;
    box-shadow: 0 4px 20px rgba(92,74,114,0.10) !important;
    position: relative;
    padding: 6px 14px !important;
  }

  .main-header .navbar::after {
    content: '';
    position: absolute;
    bottom: 0;
    left: 0;
    right: 0;
    height: 3px;
    background: linear-gradient(90deg, #9b8ec4, #f4a0aa, #7ec8b8, #f2c4a0, #9b8ec4);
    background-size: 200% 100%;
    animation: gradient-flow 4s linear infinite;
  }

  @keyframes gradient-flow {
    0% { background-position: 0% 50%; }
    100% { background-position: 200% 50%; }
  }

  .main-header.navbar .navbar-nav,
  .main-header.navbar .nav-item {
    display: flex !important;
    align-items: center !important;
  }

  .main-header .navbar .nav-link,
  .main-header .navbar .navbar-nav > li > a {
    color: #5c4a72 !important;
    display: inline-flex !important;
    align-items: center !important;
    margin-top: 0 !important;
    margin-bottom: 0 !important;
    padding-top: 0 !important;
    padding-bottom: 0 !important;
  }

  /* Creative Pushmenu Hamburger Button (Fix Missing Icon Box) */
  .main-header .nav-link[data-widget='pushmenu'] {
    display: inline-flex !important;
    align-items: center !important;
    justify-content: center !important;
    width: 42px !important;
    height: 42px !important;
    margin: 0 10px 0 6px !important;
    padding: 0 !important;
    border-radius: 12px !important;
    background: linear-gradient(135deg, #f5f0ff 0%, #ede8f8 100%) !important;
    border: 1.5px solid #dcd4ec !important;
    box-shadow: 0 3px 10px rgba(92, 74, 114, 0.12) !important;
    transition: all 0.25s cubic-bezier(0.34, 1.56, 0.64, 1) !important;
    cursor: pointer !important;
  }

  .main-header .nav-link[data-widget='pushmenu']:hover {
    background: linear-gradient(135deg, #9b8ec4 0%, #7b68a0 100%) !important;
    border-color: #7b68a0 !important;
    transform: scale(1.08) rotate(3deg) !important;
    box-shadow: 0 6px 18px rgba(123, 104, 160, 0.35) !important;
  }

  /* Hide broken FontAwesome square icon */
  .main-header .nav-link[data-widget='pushmenu'] i,
  .main-header .nav-link[data-widget='pushmenu'] .fa,
  .main-header .nav-link[data-widget='pushmenu'] .fas {
    display: none !important;
  }

  /* Custom 3-bar Creative Hamburger Icon */
  .main-header .nav-link[data-widget='pushmenu']::before {
    content: '' !important;
    display: block !important;
    width: 18px !important;
    height: 2.5px !important;
    background: #5c4a72 !important;
    border-radius: 3px !important;
    box-shadow: 0 5.5px 0 #5c4a72, 0 -5.5px 0 #5c4a72 !important;
    transition: all 0.25s ease !important;
  }

  .main-header .nav-link[data-widget='pushmenu']:hover::before {
    background: #ffffff !important;
    box-shadow: 0 5.5px 0 #ffffff, 0 -5.5px 0 #ffffff !important;
  }

  /* Year Capsule Button (Navbar Right) */
  .creative-year-capsule {
    display: inline-flex;
    align-items: center;
    gap: 8px;
    background: linear-gradient(135deg, #ede8f8 0%, #fdf8f5 100%);
    border: 1.5px solid #dcd4ec;
    border-radius: 20px;
    padding: 7px 16px;
    box-shadow: 0 3px 12px rgba(92, 74, 114, 0.10);
    transition: all 0.25s ease;
    margin-top: 4px;
    cursor: default;
  }

  .creative-year-capsule:hover {
    transform: translateY(-2px);
    box-shadow: 0 6px 20px rgba(92, 74, 114, 0.16);
    background: linear-gradient(135deg, #f5f0ff 0%, #ffffff 100%);
  }

  /* Language Selector Capsule (Navbar Right) */
  .lang-selector-box {
    display: inline-flex;
    align-items: center;
    background: linear-gradient(135deg, #ffffff 0%, #f5f0ff 100%);
    border: 1.5px solid #dcd4ec;
    border-radius: 20px;
    padding: 2px 10px;
    box-shadow: 0 3px 12px rgba(92, 74, 114, 0.10);
    margin-right: 10px;
    margin-top: 4px;
    transition: all 0.25s ease;
  }

  .lang-selector-box:hover {
    border-color: #9b8ec4;
    box-shadow: 0 5px 18px rgba(123, 104, 160, 0.25);
    transform: translateY(-2px);
  }

  .lang-select-input {
    border: none !important;
    background: transparent !important;
    font-size: 12px !important;
    font-weight: 700 !important;
    color: #5c4a72 !important;
    padding: 5px 6px !important;
    cursor: pointer !important;
    outline: none !important;
    box-shadow: none !important;
  }

  .lang-select-input:focus {
    outline: none !important;
    box-shadow: none !important;
  }

  .capsule-glow-dot {
    width: 8px;
    height: 8px;
    background: #7ec8b8;
    border-radius: 50%;
    box-shadow: 0 0 10px #7ec8b8;
    display: inline-block;
  }

  .capsule-tag {
    background: linear-gradient(135deg, #9b8ec4, #7b68a0);
    color: #ffffff;
    font-size: 9.5px;
    font-weight: 800;
    padding: 2px 8px;
    border-radius: 12px;
    letter-spacing: 0.5px;
    box-shadow: 0 2px 6px rgba(123, 104, 160, 0.3);
  }

  /* Micro-interactions for Sidebar custom badge */
  .sidebar-menu > li > a:hover .custom-sidebar-icon {
    transform: scale(1.15) rotate(6deg) !important;
  }

  .sidebar-menu > li.active > a .custom-sidebar-icon {
    background: rgba(255,255,255,0.9) !important;
    box-shadow: 0 4px 12px rgba(0,0,0,0.15) !important;
    transform: scale(1.05) !important;
  }

  .card:hover .card-header-badge {
    transform: scale(1.15) rotate(5deg) !important;
    transition: transform 0.25s ease !important;
  }

  #back-to-top-btn {
    background: linear-gradient(135deg, #9b8ec4, #7b68a0) !important;
    border: none !important;
    border-radius: 50% !important;
    box-shadow: 0 4px 14px rgba(155,142,196,0.4) !important;
  }

  /* =========================================================
     CARDS — Glassmorphism with decorative header stripe
  ========================================================= */
  .card {
    border-radius: 20px !important;
    box-shadow: 0 4px 24px rgba(92,74,114,0.08), 0 1px 4px rgba(92,74,114,0.04) !important;
    border: 1px solid rgba(240,234,248,0.7) !important;
    overflow: hidden;
    transition: box-shadow 0.35s ease, transform 0.25s ease;
    background: rgba(255,255,255,0.95) !important;
    backdrop-filter: blur(10px);
  }

  .card:hover {
    box-shadow: 0 10px 40px rgba(92,74,114,0.15), 0 3px 10px rgba(92,74,114,0.06) !important;
    transform: translateY(-3px);
  }

  .card-header {
    background: linear-gradient(135deg, #5c4a72 0%, #7b68a0 30%, #9b8ec4 60%, #b8a0d4 100%) !important;
    color: #ffffff !important;
    font-weight: 700 !important;
    border-radius: 20px 20px 0 0 !important;
    padding: 15px 22px !important;
    font-size: 13.5px !important;
    letter-spacing: 0.3px;
    border-bottom: none !important;
    position: relative;
    overflow: hidden;
    text-shadow: 0 1px 3px rgba(0,0,0,0.12);
  }

  .card-header::before {
    content: '';
    position: absolute;
    top: 0;
    right: 0;
    width: 120px;
    height: 100%;
    background: linear-gradient(135deg, transparent 30%, rgba(255,255,255,0.08) 50%, transparent 70%);
    pointer-events: none;
  }

  .card-header::after {
    content: '';
    position: absolute;
    bottom: 0;
    left: 0;
    right: 0;
    height: 3px;
    background: linear-gradient(90deg, #f4a0aa, #f2c4a0, #7ec8b8, #a0d4f4);
  }

  .card-header .fa, .card-header .fas, .card-header .far, .card-header .nav-icon {
    color: rgba(255,255,255,0.9) !important;
  }

  .card-body {
    background: #ffffff !important;
    padding: 18px !important;
  }

  .card-tools .btn { color: rgba(61,52,80,0.6) !important; }
  .card-tools .btn:hover { color: #3d3450 !important; }

  /* =========================================================
     VALUE BOXES — Pastel Gradient
  ========================================================= */
  .small-box {
    border-radius: 18px !important;
    overflow: hidden !important;
    box-shadow: 0 4px 18px rgba(92,74,114,0.14) !important;
    transition: transform 0.25s ease, box-shadow 0.25s ease !important;
  }

  .small-box:hover {
    transform: translateY(-3px) !important;
    box-shadow: 0 10px 28px rgba(92,74,114,0.20) !important;
  }

  .small-box.bg-danger {
    background: linear-gradient(135deg, #f4a0aa 0%, #f7bec4 60%, #fdd8db 100%) !important;
    color: #5a1a22 !important;
  }

  .small-box.bg-warning {
    background: linear-gradient(135deg, #f2c97a 0%, #f7dfa0 60%, #faeec8 100%) !important;
    color: #5a3c0a !important;
  }

  .small-box.bg-teal {
    background: linear-gradient(135deg, #7ec8b8 0%, #a8dfd4 60%, #c8f0e8 100%) !important;
    color: #15483e !important;
  }

  .small-box.bg-navy {
    background: linear-gradient(135deg, #9b8ec4 0%, #b8aed8 60%, #d4ccec 100%) !important;
    color: #2d1f52 !important;
  }

  .small-box .inner h3 {
    font-size: 2.3rem !important;
    font-weight: 800 !important;
    letter-spacing: -0.5px;
    color: inherit !important;
  }

  .small-box .inner p {
    font-size: 12.5px !important;
    font-weight: 600 !important;
    color: inherit !important;
  }

  .small-box .icon { opacity: 0.18 !important; font-size: 65px !important; }

  .small-box-footer {
    padding: 7px 15px !important;
    background: rgba(0,0,0,0.12) !important;
    font-size: 12px !important;
    font-weight: 600 !important;
    color: rgba(0,0,0,0.75) !important;
    display: block !important;
    opacity: 1 !important;
  }

  .small-box-footer:hover {
    color: rgba(0,0,0,0.90) !important;
    text-decoration: none !important;
  }

  /* =========================================================
     INTERPRETATION BOX
  ========================================================= */
  .interp-box {
    background: linear-gradient(145deg, #fdf8f5 0%, #f5f0ff 100%);
    border-left: 4px solid #f2c4a0;
    border-radius: 12px;
    padding: 14px 18px;
    margin-top: 12px;
    font-size: 13px;
    line-height: 1.75;
    color: #3d3450;
    box-shadow: 0 2px 10px rgba(92,74,114,0.07);
  }

  .interp-box strong { color: #5c4a72; }

  .interp-title {
    font-weight: 700;
    font-size: 13.5px;
    color: #7b68a0;
    margin-bottom: 8px;
    display: flex;
    align-items: center;
    gap: 6px;
  }

  /* =========================================================
     SLIDERS — Peach / Lavender accent
  ========================================================= */
  .irs--shiny .irs-bar {
    background: linear-gradient(90deg, #c8bde0, #9b8ec4) !important;
    border-top: 1px solid #b8aed8 !important;
    border-bottom: 1px solid #b8aed8 !important;
    height: 5px !important;
  }

  .irs--shiny .irs-line {
    height: 5px !important;
    border-radius: 3px !important;
    background: #f0eaf8 !important;
  }

  .irs--shiny .irs-handle {
    background: #ffffff !important;
    border: 2.5px solid #9b8ec4 !important;
    box-shadow: 0 2px 10px rgba(155,142,196,0.35) !important;
    width: 20px !important;
    height: 20px !important;
    top: 23px !important;
  }

  .irs--shiny .irs-from,
  .irs--shiny .irs-to,
  .irs--shiny .irs-single {
    background: linear-gradient(135deg, #9b8ec4, #7b68a0) !important;
    color: #ffffff !important;
    border-radius: 8px !important;
    font-weight: 600 !important;
    font-size: 11px !important;
    padding: 3px 9px !important;
  }

  /* =========================================================
     TABS
  ========================================================= */
  .nav-tabs { border-bottom: 2px solid #f0eaf8 !important; }

  .nav-tabs .nav-link {
    color: #8b7fa8 !important;
    font-weight: 500 !important;
    border-radius: 10px 10px 0 0 !important;
    padding: 8px 16px !important;
    transition: all 0.2s ease !important;
  }

  .nav-tabs .nav-link.active {
    background: linear-gradient(135deg, #c8bde0, #9b8ec4) !important;
    color: #3d3450 !important;
    border-color: transparent !important;
    font-weight: 700 !important;
    box-shadow: 0 -2px 10px rgba(155,142,196,0.25) !important;
  }

  .nav-tabs .nav-link:hover:not(.active) {
    background: #f5f0ff !important;
    color: #5c4a72 !important;
  }

  /* =========================================================
     SELECT INPUT & FORM
  ========================================================= */
  .selectize-input {
    border-radius: 10px !important;
    border: 1.5px solid #e4dff5 !important;
    box-shadow: 0 1px 4px rgba(92,74,114,0.07) !important;
    padding: 8px 12px !important;
    font-size: 13px !important;
    background: #fdfaff !important;
  }

  .selectize-input.focus {
    border-color: #9b8ec4 !important;
    box-shadow: 0 0 0 3px rgba(155,142,196,0.18) !important;
  }

  .selectize-dropdown {
    border-radius: 12px !important;
    box-shadow: 0 8px 24px rgba(92,74,114,0.14) !important;
    border: 1px solid #e4dff5 !important;
  }

  .selectize-dropdown-content .option:hover {
    background: #f0eaf8 !important;
    color: #5c4a72 !important;
  }

  .selectize-dropdown-content .option.selected {
    background: linear-gradient(135deg, #c8bde0, #9b8ec4) !important;
    color: #3d3450 !important;
  }

  /* =========================================================
     SECTION TITLE
  ========================================================= */
  .section-title {
    font-size: 17px;
    font-weight: 700;
    color: #5c4a72;
    border-bottom: 3px solid #f2c4a0;
    padding-bottom: 6px;
    margin-bottom: 16px;
  }

  /* =========================================================
     DT TABLE
  ========================================================= */
  table.dataTable thead th {
    background: linear-gradient(135deg, #c8bde0 0%, #a89ecf 100%) !important;
    color: #3d3450 !important;
    font-weight: 700 !important;
    font-size: 12.5px !important;
    padding: 11px 14px !important;
    border: none !important;
  }

  table.dataTable tbody tr:hover { background: #f5f0ff !important; }
  table.dataTable tbody tr.even  { background: rgba(248,245,255,0.7) !important; }

  .dataTables_wrapper .dataTables_paginate .paginate_button.current,
  .dataTables_wrapper .dataTables_paginate .paginate_button.current:hover {
    background: linear-gradient(135deg, #c8bde0, #9b8ec4) !important;
    color: #3d3450 !important;
    border-radius: 8px !important;
    border: none !important;
    font-weight: 700 !important;
  }

  .dataTables_wrapper .dataTables_filter input {
    border-radius: 20px !important;
    border: 1.5px solid #e4dff5 !important;
    padding: 5px 14px !important;
    font-size: 13px !important;
    background: #fdfaff !important;
  }

  .dataTables_wrapper .dataTables_filter input:focus {
    border-color: #9b8ec4 !important;
    outline: none !important;
    box-shadow: 0 0 0 3px rgba(155,142,196,0.15) !important;
  }

  /* =========================================================
     DOWNLOAD BUTTON
  ========================================================= */
  .btn-download {
    background: linear-gradient(135deg, #f4a0aa 0%, #f7bec4 100%) !important;
    color: #6b2a35 !important;
    border: none !important;
    border-radius: 10px !important;
    font-weight: 700 !important;
    font-size: 12.5px !important;
    padding: 9px 18px !important;
    min-height: 40px !important;
    display: inline-flex !important;
    align-items: center !important;
    justify-content: center !important;
    gap: 6px !important;
    white-space: nowrap !important;
    box-shadow: 0 4px 14px rgba(244,160,170,0.35) !important;
    transition: all 0.25s ease !important;
    letter-spacing: 0.2px;
  }

  .btn-download:hover {
    background: linear-gradient(135deg, #f08090 0%, #f4a8b2 100%) !important;
    color: #6b2a35 !important;
    box-shadow: 0 6px 20px rgba(244,160,170,0.5) !important;
    transform: translateY(-1px);
  }

  /* =========================================================
     FOOTER
  ========================================================= */
  .main-footer {
    background: linear-gradient(90deg, #f5f0ff 0%, #fdf8f5 100%) !important;
    color: #8b7fa8 !important;
    border-top: 1px solid #e8dff5 !important;
    font-size: 12px !important;
  }

  /* =========================================================
     SCROLLBAR — Lavender soft
  ========================================================= */
  ::-webkit-scrollbar { width: 7px; height: 7px; }
  ::-webkit-scrollbar-track { background: #f5f0ff; border-radius: 10px; }
  ::-webkit-scrollbar-thumb { background: linear-gradient(180deg, #c8bde0, #9b8ec4); border-radius: 10px; }
  ::-webkit-scrollbar-thumb:hover { background: linear-gradient(180deg, #9b8ec4, #7b68a0); }

  /* =========================================================
     MISC BADGES & LABELS
  ========================================================= */
  .badge-gold   { background: linear-gradient(135deg,#f7dfa0,#f2c97a); color:#6b5020; padding:4px 11px; border-radius:20px; font-size:11.5px; font-weight:700; }
  .badge-violet { background: linear-gradient(135deg,#c8bde0,#9b8ec4); color:#3d3450; padding:4px 11px; border-radius:20px; font-size:11.5px; font-weight:700; }
  .badge-rose   { background: linear-gradient(135deg,#f4a0aa,#f7bec4); color:#6b2a35; padding:4px 11px; border-radius:20px; font-size:11.5px; font-weight:700; }

  label {
    color: #5c4a72 !important;
    font-weight: 600 !important;
    font-size: 12.5px !important;
  }

  .content-wrapper { background: transparent !important; }
  .content { padding: 20px 24px !important; }

  /* =========================================================
     PLOTLY chart
  ========================================================= */
  .js-plotly-plot { border-radius: 10px !important; }
  .modebar-btn path { fill: #9b8ec4 !important; }
  .modebar-btn:hover path { fill: #5c4a72 !important; }

  /* =========================================================
     HOME / BERANDA PAGE STYLES (Soft Sakura Theme)
  ========================================================= */
  .home-hero-card {
    background: linear-gradient(135deg, rgba(255,255,255,0.95) 0%, rgba(253,248,245,0.92) 50%, rgba(245,240,255,0.95) 100%) !important;
    border-radius: 20px !important;
    border: 1px solid rgba(232, 223, 245, 0.85) !important;
    box-shadow: 0 10px 35px rgba(92, 74, 114, 0.08) !important;
    padding: 30px 32px !important;
    margin-bottom: 22px !important;
    position: relative;
    overflow: hidden;
  }
  .home-hero-card::before {
    content: '';
    position: absolute;
    top: -60px;
    right: -60px;
    width: 240px;
    height: 240px;
    background: radial-gradient(circle, rgba(244,160,170,0.18) 0%, rgba(155,142,196,0.1) 50%, transparent 70%);
    border-radius: 50%;
    pointer-events: none;
  }
  .home-hero-badge {
    display: inline-flex;
    align-items: center;
    gap: 6px;
    background: rgba(155, 142, 196, 0.12);
    color: #5c4a72;
    border: 1px solid rgba(155, 142, 196, 0.3);
    border-radius: 30px;
    padding: 4px 14px;
    font-size: 11.5px;
    font-weight: 700;
    margin-right: 8px;
    margin-bottom: 8px;
  }
  .btn-hero-primary {
    background: linear-gradient(135deg, #7b68a0 0%, #9b8ec4 50%, #f4a0aa 100%) !important;
    color: #ffffff !important;
    border: none !important;
    border-radius: 30px !important;
    font-weight: 700 !important;
    font-size: 14.5px !important;
    padding: 12px 28px !important;
    box-shadow: 0 6px 20px rgba(123, 104, 160, 0.35) !important;
    transition: all 0.3s cubic-bezier(0.4, 0, 0.2, 1) !important;
    display: inline-flex !important;
    align-items: center !important;
    gap: 8px !important;
    cursor: pointer !important;
  }
  .btn-hero-primary:hover {
    transform: translateY(-2px) scale(1.02) !important;
    box-shadow: 0 10px 28px rgba(123, 104, 160, 0.45) !important;
    color: #ffffff !important;
  }
  .home-pill-stat {
    display: flex;
    align-items: center;
    gap: 14px;
    background: #ffffff;
    border-radius: 14px;
    padding: 14px 18px;
    border: 1px solid rgba(232, 223, 245, 0.7);
    box-shadow: 0 4px 14px rgba(92, 74, 114, 0.04);
    height: 100%;
    transition: transform 0.25s ease, box-shadow 0.25s ease;
  }
  .home-pill-stat:hover {
    transform: translateY(-3px);
    box-shadow: 0 8px 24px rgba(92, 74, 114, 0.09);
  }
  .home-stat-icon {
    width: 44px;
    height: 44px;
    border-radius: 12px;
    display: flex;
    align-items: center;
    justify-content: center;
    font-size: 22px;
    flex-shrink: 0;
  }
  .home-issue-box {
    background: #ffffff;
    border-radius: 16px;
    padding: 22px;
    height: 100%;
    border: 1px solid rgba(232, 223, 245, 0.8);
    box-shadow: 0 4px 16px rgba(92, 74, 114, 0.04);
    transition: transform 0.25s ease, box-shadow 0.25s ease;
    display: flex;
    flex-direction: column;
    justify-content: space-between;
  }
  .home-issue-box:hover {
    transform: translateY(-3px);
    box-shadow: 0 10px 26px rgba(92, 74, 114, 0.1);
  }
  .home-nav-card {
    background: #ffffff;
    border-radius: 16px;
    padding: 20px;
    height: 100%;
    border: 1px solid rgba(232, 223, 245, 0.85);
    box-shadow: 0 4px 16px rgba(92, 74, 114, 0.04);
    transition: all 0.25s cubic-bezier(0.4, 0, 0.2, 1);
    display: flex;
    flex-direction: column;
    justify-content: space-between;
  }
  .home-nav-card:hover {
    transform: translateY(-4px);
    box-shadow: 0 12px 28px rgba(92, 74, 114, 0.1);
    border-color: rgba(155, 142, 196, 0.6);
  }
  .btn-nav-jump {
    background: linear-gradient(135deg, rgba(155,142,196,0.15) 0%, rgba(244,160,170,0.15) 100%) !important;
    color: #5c4a72 !important;
    border: 1px solid rgba(155,142,196,0.3) !important;
    border-radius: 20px !important;
    font-weight: 700 !important;
    font-size: 12px !important;
    padding: 7px 16px !important;
    transition: all 0.2s ease !important;
    display: inline-flex !important;
    align-items: center !important;
    justify-content: center !important;
    gap: 6px !important;
    width: 100% !important;
    margin-top: 14px !important;
    cursor: pointer !important;
  }
  .btn-nav-jump:hover {
    background: linear-gradient(135deg, #7b68a0 0%, #9b8ec4 100%) !important;
    color: #ffffff !important;
    border-color: transparent !important;
    box-shadow: 0 4px 14px rgba(123, 104, 160, 0.3) !important;
    transform: translateY(-1px) !important;
  }

  /* =========================================================
     BUSINESS OPPORTUNITY CARDS
  ========================================================= */
  .biz-card {
    background: linear-gradient(145deg, #ffffff 0%, #faf5fc 100%);
    border: 1px solid #e8dff5;
    border-radius: 16px;
    padding: 20px;
    margin-bottom: 16px;
    box-shadow: 0 3px 15px rgba(92,74,114,0.08);
    transition: all 0.3s ease;
  }
  .biz-card:hover {
    box-shadow: 0 6px 25px rgba(92,74,114,0.15);
    transform: translateY(-2px);
  }
  .biz-card-title {
    font-size: 15px;
    font-weight: 700;
    color: #5c4a72;
    margin-bottom: 8px;
  }
  .biz-card-subtitle {
    font-size: 12px;
    font-weight: 600;
    color: #9b8ec4;
    margin-bottom: 10px;
  }
  .biz-card-body {
    font-size: 12.5px;
    color: #3d3450;
    line-height: 1.7;
  }
  .biz-metric {
    display: inline-block;
    background: linear-gradient(135deg, #f5f0ff, #fdf8f5);
    border: 1px solid #e8dff5;
    border-radius: 10px;
    padding: 6px 14px;
    margin: 4px 4px 4px 0;
    font-size: 11.5px;
    font-weight: 600;
    color: #5c4a72;
  }
  .biz-score {
    display: inline-block;
    border-radius: 20px;
    padding: 4px 14px;
    font-size: 12px;
    font-weight: 700;
    letter-spacing: 0.3px;
  }
  .score-high { background: linear-gradient(135deg, #7ec8b8, #a8dfd4); color: #15483e; }
  .score-med  { background: linear-gradient(135deg, #f7dfa0, #f2c97a); color: #6b5020; }
  .score-low  { background: linear-gradient(135deg, #f4a0aa, #f7bec4); color: #6b2a35; }

  /* =========================================================
     INTERACTIVE ISSUE CARDS, TOOLTIPS, INSIGHT & REPORT BTN
  ========================================================= */
  .home-issue-clickable {
    cursor: pointer !important;
  }
  .home-issue-clickable:hover {
    transform: translateY(-5px) !important;
    box-shadow: 0 12px 28px rgba(123, 104, 160, 0.16) !important;
    border-color: rgba(155, 142, 196, 0.65) !important;
  }
  .issue-action-link {
    font-size: 11px;
    font-weight: 700;
    color: #7b68a0 !important;
    text-decoration: none !important;
    display: inline-flex;
    align-items: center;
    gap: 4px;
    transition: transform 0.2s ease, color 0.2s ease;
  }
  .home-issue-clickable:hover .issue-action-link {
    color: #5c4a72 !important;
    transform: translateX(3px);
  }
  .card-header {
    display: flex !important;
    align-items: center !important;
    justify-content: space-between !important;
  }
  .card-title {
    flex: 1 1 auto !important;
    min-width: 0 !important;
    margin-bottom: 0 !important;
  }
  .card-info-tooltip {
    display: inline-flex;
    align-items: center;
    justify-content: center;
    width: 24px;
    height: 24px;
    border-radius: 50%;
    background: rgba(255, 255, 255, 0.28);
    color: #ffffff;
    font-size: 13px;
    cursor: help;
    flex-shrink: 0;
    transition: all 0.2s ease;
  }
  .card-info-tooltip:hover {
    background: rgba(255, 255, 255, 0.5);
    transform: scale(1.1);
  }
  .tooltip-inner {
    background-color: #5c4a72 !important;
    color: #fdf8f5 !important;
    border-radius: 10px !important;
    padding: 8px 12px !important;
    font-size: 11.5px !important;
    max-width: 280px !important;
    text-align: left !important;
    box-shadow: 0 6px 20px rgba(92,74,114,0.25) !important;
  }
  .bs-tooltip-left .arrow::before, .bs-tooltip-auto[x-placement^='left'] .arrow::before {
    border-left-color: #5c4a72 !important;
  }
  .ekon-insight-box {
    background: linear-gradient(135deg, rgba(245,240,255,0.95) 0%, rgba(253,248,245,0.95) 100%);
    border: 1px solid #e4dff5;
    border-left: 4px solid #9b8ec4;
    border-radius: 12px;
    padding: 12px 16px;
    margin-bottom: 14px;
    box-shadow: 0 3px 12px rgba(92,74,114,0.06);
  }
  .btn-download-report {
    background: linear-gradient(135deg, #7ec8b8 0%, #a8dfd4 100%) !important;
    color: #15483e !important;
    border: none !important;
    border-radius: 10px !important;
    font-weight: 700 !important;
    font-size: 12.5px !important;
    padding: 9px 18px !important;
    min-height: 40px !important;
    display: inline-flex !important;
    align-items: center !important;
    justify-content: center !important;
    gap: 6px !important;
    white-space: nowrap !important;
    box-shadow: 0 4px 14px rgba(126,200,184,0.35) !important;
    transition: all 0.25s ease !important;
    letter-spacing: 0.2px;
  }
  .btn-download-report:hover {
    background: linear-gradient(135deg, #63b9a6 0%, #8cd4c5 100%) !important;
    color: #15483e !important;
    box-shadow: 0 6px 20px rgba(126,200,184,0.5) !important;
    transform: translateY(-1px);
  }

  /* =========================================================
     MOBILE & SMALL VIEWPORT RESPONSIVENESS (360px - 767.98px)
  ========================================================= */
  @media (max-width: 767.98px) {
    .content {
      padding: 12px 10px !important;
    }
    .main-header .navbar {
      padding: 6px 10px !important;
      flex-wrap: nowrap !important;
    }
    .main-header .nav-link[data-widget='pushmenu'] {
      width: 36px !important;
      height: 36px !important;
      margin: 0 6px 0 0 !important;
      flex-shrink: 0 !important;
    }
    .header-synthesis-capsule {
      height: 36px !important;
      padding: 0 10px !important;
      font-size: 10.5px !important;
      max-width: 46vw !important;
      white-space: nowrap !important;
      overflow: hidden !important;
      text-overflow: ellipsis !important;
    }
    .header-synthesis-capsule .i18n {
      overflow: hidden !important;
      text-overflow: ellipsis !important;
      white-space: nowrap !important;
      display: inline-block !important;
      max-width: calc(46vw - 36px) !important;
    }
    .header-synthesis-sub {
      display: none !important;
    }
    .creative-year-capsule {
      display: none !important;
    }
    .lang-selector-box {
      padding: 3px 8px !important;
      gap: 4px !important;
    }
    .lang-select-input {
      font-size: 11px !important;
      max-width: 102px !important;
    }
    .tab-pane .row > [class*='col-sm-'],
    .tab-pane .row > [class*='col-md-'] {
      flex: 0 0 100% !important;
      max-width: 100% !important;
      margin-bottom: 12px !important;
    }
    .home-hero-card {
      padding: 18px 16px !important;
      border-radius: 16px !important;
    }
    .home-hero-title {
      font-size: 1.45rem !important;
      line-height: 1.3 !important;
    }
    .home-hero-badge {
      font-size: 10.5px !important;
      padding: 3px 10px !important;
    }
    .btn-hero-primary {
      width: 100% !important;
      justify-content: center !important;
      font-size: 13.5px !important;
      padding: 11px 18px !important;
    }
    .home-pill-stat,
    .home-issue-box,
    .home-nav-card {
      padding: 16px !important;
    }
    .home-readmore-badge {
      font-size: 10.5px !important;
      padding: 2px 8px !important;
    }
    .explore-controls-row {
      flex-direction: column !important;
      align-items: stretch !important;
      gap: 14px !important;
    }
    .explore-controls-row > div {
      flex: 1 1 100% !important;
      width: 100% !important;
      min-width: 0 !important;
      padding-left: 0 !important;
      padding-right: 0 !important;
      padding-bottom: 0 !important;
    }
    .explore-btn-group {
      flex-direction: column !important;
      width: 100% !important;
      gap: 10px !important;
    }
    .btn-download,
    .btn-download-report {
      width: 100% !important;
    }
    .js-plotly-plot,
    .plotly.html-widget {
      min-height: 320px !important;
      width: 100% !important;
    }
    .dataTables_wrapper .dataTables_length,
    .dataTables_wrapper .dataTables_filter {
      float: none !important;
      text-align: left !important;
      width: 100% !important;
      margin-bottom: 8px !important;
    }
    .dataTables_wrapper .dataTables_filter input {
      width: 100% !important;
      margin-left: 0 !important;
      margin-top: 4px !important;
    }
    .tooltip-inner {
      max-width: calc(100vw - 32px) !important;
      font-size: 11px !important;
    }
  }

  /* =========================================================
     HOME COLLAPSIBLE CARDS & READ MORE BADGE
  ========================================================= */
  #shiny-tab-tab_home .card-header {
    cursor: pointer !important;
    transition: filter 0.2s ease, background 0.2s ease !important;
  }
  #shiny-tab-tab_home .card-header:hover {
    filter: brightness(1.04);
  }
  #shiny-tab-tab_home .card-tools {
    margin-left: auto !important;
    padding: 0 !important;
    width: 0 !important;
    display: flex !important;
    align-items: center !important;
    overflow: hidden !important;
  }
  #shiny-tab-tab_home [data-card-widget='collapse'] {
    padding: 0 !important;
    margin: 0 !important;
    width: 0 !important;
    min-width: 0 !important;
    border: none !important;
    overflow: hidden !important;
  }
  #shiny-tab-tab_home [data-card-widget='collapse'] i,
  #shiny-tab-tab_home [data-card-widget='collapse'] svg {
    display: none !important;
  }
  .home-readmore-badge {
    display: inline-flex;
    align-items: center;
    background: rgba(255, 255, 255, 0.25);
    color: #ffffff;
    border: 1px solid rgba(255, 255, 255, 0.45);
    border-radius: 20px;
    padding: 3px 10px;
    font-size: 11px;
    font-weight: 600;
    white-space: nowrap;
    flex-shrink: 0;
  }
  .card.collapsed-card .readmore-when-expanded {
    display: none !important;
  }
  .card:not(.collapsed-card) .readmore-when-collapsed {
    display: none !important;
  }
"))

# =============================================================================
# UI
# =============================================================================
ui <- bs4DashPage(
  title = "GentriDash Barcelona",
  freshTheme = NULL,
  dark = NULL,
  help = NULL,
  scrollToTop = TRUE,

  header = bs4DashNavbar(
    title = bs4DashBrand(
      title = tags$span(
        style = "display: flex; align-items: center; gap: 6px;",
        tags$span(
          style = "font-size: 20px; filter: drop-shadow(0 2px 4px rgba(0,0,0,0.15));",
          "\U0001F3D9\uFE0F"
        ),
        tags$span(
          style = "font-weight: 800; font-size: 16px; letter-spacing: 0.5px;",
          "GentriDash"
        ),
        tags$span(
          style = "font-size: 10px; font-weight: 600; opacity: 0.85; margin-left: 2px;
                   background: rgba(255,255,255,0.25); padding: 2px 8px; border-radius: 10px;",
          "Barcelona"
        )
      ),
      color = "navy"
    ),
    tags$li(
      class = "nav-item d-flex align-items-center",
      tags$a(
        class = "nav-link",
        style = "padding: 0; margin: 0; display: inline-flex; align-items: center;",
        tags$span(
          class = "header-synthesis-capsule",
          style = "display: inline-flex; align-items: center; gap: 8px; height: 42px;
                   background: linear-gradient(135deg, #f5f0ff, #fdf8f5);
                   border: 1px solid #e8dff5; border-radius: 12px;
                   padding: 0 16px; margin: 0; font-size: 11.5px; color: #5c4a72;
                   box-shadow: 0 2px 8px rgba(92,74,114,0.08);",
          tags$span(style = "font-size: 14px; flex-shrink: 0;", "\U0001F4DA"),
          i18n_text("Synthesis of 10 Academic Journals", "Sintesis 10 Jurnal Akademis"),
          tags$span(class = "header-synthesis-sub", style = "color: #b8aed8; font-weight: 400;", "|"),
          tags$span(class = "header-synthesis-sub", i18n_text("Airbnb Impact & Housing Crisis", "Dampak Airbnb & Krisis Perumahan"))
        )
      )
    ),
    rightUi = tagList(
      tags$li(
        class = "dropdown nav-item",
        tags$div(
          class = "lang-selector-box",
          tags$span(style = "font-size: 14px; margin-right: 2px;", "\U0001F310"),
          tags$select(
            id = "selected_lang",
            class = "lang-select-input",
            tags$option(value = "en", selected = "selected", "\U0001F1EC\U0001F1E7 English"),
            tags$option(value = "id", "\U0001F1EE\U0001F1E9 Indonesia")
          )
        )
      ),
      tags$li(
        class = "dropdown nav-item",
        tags$div(
          class = "creative-year-capsule",
          tags$span(class = "capsule-glow-dot"),
          tags$span(style = "font-size: 15px;", "\U0001F5D3\uFE0F"),
          tags$span(style = "font-weight: 700; color: #5c4a72; font-size: 12.5px;", "2015 \u2013 2023"),
          tags$span(class = "capsule-tag", i18n_text("SYNTHESIS", "SINTESIS"))
        )
      )
    )
  ),

  sidebar = bs4DashSidebar(
    custom_css,
    bs4SidebarMenu(
      id = "sidebar_menu",
      bs4SidebarMenuItem(
        i18n_text("Home", "Beranda"),
        tabName  = "tab_home",
        icon     = make_menu_icon("\U0001F3E0", "linear-gradient(135deg, #ffd6e0, #fde2e4)")
      ),
      bs4SidebarMenuItem(
        i18n_text("Executive Overview", "Ringkasan Eksekutif"),
        tabName  = "tab_overview",
        icon     = make_menu_icon("\U0001F4CA", "linear-gradient(135deg, #ffd6e0, #ffefef)")
      ),
      bs4SidebarMenuItem(
        i18n_text("Econometric Simulator", "Simulator Ekonometrika"),
        tabName = "tab_ekon",
        icon    = make_menu_icon("\U0001F39B\uFE0F", "linear-gradient(135deg, #e0d4fc, #f5f0ff)")
      ),
      bs4SidebarMenuItem(
        i18n_text("Eviction Crisis & PEUAT", "Krisis Penggusuran & PEUAT"),
        tabName = "tab_penggusuran",
        icon    = make_menu_icon("\u2696\uFE0F", "linear-gradient(135deg, #ffe5d9, #fff1e6)")
      ),
      bs4SidebarMenuItem(
        i18n_text("Spatial Vulnerability Lab", "Lab Kerentanan Spasial"),
        tabName = "tab_kerentanan",
        icon    = make_menu_icon("\U0001F5FA\uFE0F", "linear-gradient(135deg, #d8f3dc, #e8f8f5)")
      ),
      bs4SidebarMenuItem(
        i18n_text("Descriptive Regression", "Regresi Deskriptif"),
        tabName = "tab_regression",
        icon    = make_menu_icon("\U0001F4C8", "linear-gradient(135deg, #ede9fe, #fae8ff)")
      ),
      bs4SidebarMenuItem(
        i18n_text("Business Opportunities", "Peluang Bisnis"),
        tabName = "tab_business",
        icon    = make_menu_icon("\U0001F4A1", "linear-gradient(135deg, #fef08a, #fffbeb)")
      ),
      bs4SidebarMenuItem(
        i18n_text("Data Exploration & Download", "Eksplorasi Data & Unduh"),
        tabName = "tab_eksplorasi",
        icon    = make_menu_icon("\U0001F4BE", "linear-gradient(135deg, #e0f2fe, #f0f9ff)")
      )
    )
  ),

  body = bs4DashBody(
    tags$head(
      tags$script(HTML("
        function switchLanguage(lang) {
          if (!lang) lang = 'en';
          try { localStorage.setItem('gentridash_lang', lang); } catch(e) {}
          $('#selected_lang').val(lang);
          $('.i18n').each(function() {
            var text = $(this).attr('data-' + lang);
            if (text !== undefined && text !== false && text !== '') {
              $(this).html(text);
            }
          });
          $('.i18n-tip').each(function() {
            var tip = $(this).attr('data-' + lang + '-tip');
            if (tip !== undefined && tip !== false && tip !== '') {
              $(this).attr('title', tip).attr('data-original-title', tip);
              if (typeof $(this).tooltip === 'function') {
                try { $(this).tooltip('dispose'); } catch(e) {}
                $(this).tooltip({ container: 'body', html: true, boundary: 'viewport', placement: 'auto', trigger: 'hover focus click' });
              }
            }
          });
        }
        $(document).on('change', '#selected_lang', function() {
          var lang = $(this).val();
          switchLanguage(lang);
          Shiny.setInputValue('selected_lang', lang);
        });
        $(document).on('click', '#shiny-tab-tab_home .card-header', function(e) {
          if (!$(e.target).closest('.card-tools, button, a').length) {
            $(this).find('[data-card-widget=collapse]').trigger('click');
          }
        });
        $(document).on('shiny:sessioninitialized', function() {
          var saved = 'en';
          try { saved = localStorage.getItem('gentridash_lang') || 'en'; } catch(e) {}
          var lang = (saved === 'id' || saved === 'en') ? saved : 'en';
          switchLanguage(lang);
          Shiny.setInputValue('selected_lang', lang);
        });
      "))
    ),
    bs4TabItems(

      # ===========================================================================
      # TAB 0: HOME / BERANDA (LANDING & INTRODUCTION)
      # ===========================================================================
      bs4TabItem(
        tabName = "tab_home",

        # --- HERO BANNER & CORE ISSUE STATEMENT ---
        tags$div(
          class = "home-hero-card",
          tags$div(
            tags$span(class = "home-hero-badge", i18n_text("\U0001F4DA Synthesis of 10 Academic Journals (2015\u20132023)", "\U0001F4DA Sintesis 10 Jurnal Akademik (2015\u20132023)")),
            tags$span(class = "home-hero-badge", i18n_text("\U0001F3D9\uFE0F Barcelona Focus & Multi-City Panel", "\U0001F3D9\uFE0F Fokus Kasus Barcelona & Panel Lintas Kota")),
            tags$span(class = "home-hero-badge", i18n_text("\u2696\uFE0F Tourism Gentrification & Housing Crisis", "\u2696\uFE0F Gentrifikasi Wisata & Krisis Perumahan"))
          ),
          tags$h2(
            class = "home-hero-title",
            style = "color: #5c4a72; font-weight: 800; font-size: clamp(1.35rem, 2.2vw, 1.65rem); line-height: 1.35; margin-top: 10px; margin-bottom: 12px;",
            i18n_text(
              "GentriDash Barcelona: Navigating the Nexus of Tourism Gentrification, Housing Crisis & Policy Solutions",
              "GentriDash Barcelona: Menavigasi Keterkaitan Gentrifikasi Wisata, Krisis Perumahan & Solusi Kebijakan"
            )
          ),
          tags$p(
            style = "color: #5c4a72; font-size: 14.5px; line-height: 1.65; max-width: 1050px; margin-bottom: 20px; opacity: 0.92;",
            i18n_text(
              "An interactive empirical analytics platform synthesizing findings from 10 peer-reviewed academic journals (2015\u20132023). This dashboard examines how the explosive proliferation of Short-Term Rentals (STR / Airbnb) and mass tourism pressures housing affordability, escalates rental burdens, triggers tenant evictions, and reshapes urban demography across Barcelona, while charting paths toward spatial risk mitigation and sustainable market solutions.",
              "Platform analitik interaktif berbasis sintesis 10 jurnal akademik bereputasi (2015\u20132023). Dashboard ini mengkaji secara komprehensif bagaimana proliferasi masif penyewaan jangka pendek (Short-Term Rentals / Airbnb) dan pariwisata massal menekan keterjangkauan hunian warga, memicu lonjakan harga sewa, melipatgandakan kasus penggusuran terkait sewa, serta mengubah struktur demografi perkotaan Barcelona, sekaligus merumuskan mitigasi risiko spasial dan solusi kebijakan/bisnis berkelanjutan."
            )
          ),
          tags$div(
            style = "display: flex; gap: 12px; flex-wrap: wrap; align-items: center;",
            actionButton(
              "btn_start_explore",
              i18n_text("\U0001F680 Start Exploring Dashboard \u279C", "\U0001F680 Mulai Jelajahi Dashboard \u279C"),
              class = "btn-hero-primary",
              onclick = "$('[data-value=tab_overview]').click();"
            ),
            tags$span(
              style = "font-size: 12px; color: #8b7fa8; font-weight: 500;",
              i18n_text("\U0001F4A1 Tip: Switch language (English / Indonesia) anytime via the top-right navbar.", "\U0001F4A1 Tip: Beralih bahasa (Inggris / Indonesia) kapan saja melalui menu navigasi kanan atas.")
            )
          )
        ),

        # --- MINIMALIST EXPAND TIP LINE ---
        tags$div(
          style = "display: flex; align-items: center; gap: 8px; padding: 6px 14px; margin-bottom: 12px;
                   background: rgba(255, 255, 255, 0.72); border: 1px solid #e8dff5; border-radius: 12px;
                   font-size: 12.2px; color: #5c4a72; font-weight: 500;",
          i18n_text(
            "\U0001F4A1 Tip: Click any section header below to expand and read detailed insights.",
            "\U0001F4A1 Petunjuk: Klik salah satu judul bagian di bawah untuk membuka dan membaca penjelasan lengkapnya."
          )
        ),

        # --- SECTION 1: CORE ISSUES ADDRESSED (4 PILLARS) ---
        fluidRow(
          column(12,
            bs4Card(
              title       = card_title_custom("\U0001F4D6", "Core Issues Addressed by GentriDash", "Inti Masalah yang Diangkat oleh GentriDash", show_read_more = TRUE),
              width       = 12,
              solidHeader = TRUE,
              collapsible = TRUE,
              collapsed   = TRUE,
              tags$p(
                style = "color: #5c4a72; font-size: 13.5px; margin-bottom: 16px;",
                i18n_text(
                  "Mass tourism and the platformization of housing have transformed residential neighborhoods into spaces of capital accumulation. GentriDash structures this complex crisis into four interconnected empirical dimensions:",
                  "Pariwisata massal dan komodifikasi hunian digital telah mentransformasi lingkungan tempat tinggal menjadi ruang akumulasi modal ekstraktif. GentriDash menstrukturkan krisis kompleks ini ke dalam empat pilar empiris yang saling terhubung:"
                )
              ),
              fluidRow(
                column(3,
                  tags$div(
                    class = "home-issue-box home-issue-clickable",
                    onclick = "if(!$(event.target).closest('a').length) $('#lnk_issue_str')[0].click();",
                    tags$div(
                      tags$div(style = "display: flex; align-items: center; gap: 8px; margin-bottom: 8px;",
                        tags$span(style = "font-size: 20px;", "\U0001F3E2"),
                        tags$span(style = "font-weight: 700; color: #5c4a72; font-size: 13px;", i18n_text("STR Market Penetration", "Penetrasi Masif Airbnb"))
                      ),
                      tags$p(style = "font-size: 12px; color: #5c4a72; line-height: 1.55;",
                        i18n_text(
                          "Short-term rentals concentrate heavily in historical districts. In Barri G\u00F2tic, STRs reached 16.8% of total households, siphoning essential primary housing away from local residents.",
                          "Penyewaan wisata terkonsentrasi sangat pekat di pusat kota bersejarah. Di Barri G\u00F2tic, listing Airbnb mencapai 16,8% dari total rumah tangga, mengeringkan pasokan hunian bagi warga lokal."
                        )
                      )
                    ),
                    tags$div(
                      tags$div(style = "font-size: 11px; font-weight: 700; color: #0e6251; background: #e8f8f5; padding: 4px 10px; border-radius: 8px; border: 1px solid #a3e4d7; margin-bottom: 8px;",
                        i18n_text("Empirical: Cocola Gant (2016)", "Empiris: Cocola Gant (2016)")
                      ),
                      tags$div(style = "text-align: right;",
                        actionLink("lnk_issue_str", i18n_text("Spatial Lab \u279C", "Lab Spasial \u279C"), class = "issue-action-link")
                      )
                    )
                  )
                ),
                column(3,
                  tags$div(
                    class = "home-issue-box home-issue-clickable",
                    onclick = "if(!$(event.target).closest('a').length) $('#lnk_issue_rent')[0].click();",
                    tags$div(
                      tags$div(style = "display: flex; align-items: center; gap: 8px; margin-bottom: 8px;",
                        tags$span(style = "font-size: 20px;", "\U0001F4C8"),
                        tags$span(style = "font-weight: 700; color: #5c4a72; font-size: 13px;", i18n_text("Rent Surge & Overburden", "Lonjakan Sewa & Beban Biaya"))
                      ),
                      tags$p(style = "font-size: 12px; color: #5c4a72; line-height: 1.55;",
                        i18n_text(
                          "A 6.5x daily revenue premium over residential rent drove a 23% rent surge in Barcelona (2013\u201316). Over 40% of local tenants now spend >40% of their income solely on rent.",
                          "Kesenjangan tarif harian hingga 6,5x lipat mendorong lonjakan sewa kota sebesar 23% (2013\u201316). Lebih dari 40% penyewa kini terbebani biaya sewa ekstrem (>40% pendapatan)."
                        )
                      )
                    ),
                    tags$div(
                      tags$div(style = "font-size: 11px; font-weight: 700; color: #0e6251; background: #e8f8f5; padding: 4px 10px; border-radius: 8px; border: 1px solid #a3e4d7; margin-bottom: 8px;",
                        i18n_text("Empirical: Garcia-L\u00F3pez (2020)", "Empiris: Garcia-L\u00F3pez (2020)")
                      ),
                      tags$div(style = "text-align: right;",
                        actionLink("lnk_issue_rent", i18n_text("Econometric Simulator \u279C", "Simulator Ekonometrika \u279C"), class = "issue-action-link")
                      )
                    )
                  )
                ),
                column(3,
                  tags$div(
                    class = "home-issue-box home-issue-clickable",
                    onclick = "if(!$(event.target).closest('a').length) $('#lnk_issue_evict')[0].click();",
                    tags$div(
                      tags$div(style = "display: flex; align-items: center; gap: 8px; margin-bottom: 8px;",
                        tags$span(style = "font-size: 20px;", "\U0001F6AA"),
                        tags$span(style = "font-weight: 700; color: #5c4a72; font-size: 13px;", i18n_text("Evictions & Displacement", "Penggusuran & Depopulasi"))
                      ),
                      tags$p(style = "font-size: 12px; color: #5c4a72; line-height: 1.55;",
                        i18n_text(
                          "83% of judicial evictions are rent-related. In Barri G\u00F2tic, the elderly population (65+) dropped by -50%, while 45.8% of displaced locals cited radical neighborhood environmental disruption.",
                          "83% penggusuran pengadilan berakar dari sengketa sewa. Di Barri G\u00F2tic, lansia usia 65+ turun -50%, dan 45,8% warga yang pindah mengeluhkan perubahan drastis lingkungan hunian."
                        )
                      )
                    ),
                    tags$div(
                      tags$div(style = "font-size: 11px; font-weight: 700; color: #0e6251; background: #e8f8f5; padding: 4px 10px; border-radius: 8px; border: 1px solid #a3e4d7; margin-bottom: 8px;",
                        i18n_text("Empirical: CGPJ & Cocola-Gant (2020)", "Empiris: CGPJ & Cocola-Gant (2020)")
                      ),
                      tags$div(style = "text-align: right;",
                        actionLink("lnk_issue_evict", i18n_text("Evictions & PEUAT \u279C", "Krisis & PEUAT \u279C"), class = "issue-action-link")
                      )
                    )
                  )
                ),
                column(3,
                  tags$div(
                    class = "home-issue-box home-issue-clickable",
                    onclick = "if(!$(event.target).closest('a').length) $('#lnk_issue_causal')[0].click();",
                    tags$div(
                      tags$div(style = "display: flex; align-items: center; gap: 8px; margin-bottom: 8px;",
                        tags$span(style = "font-size: 20px;", "\U0001F9EA"),
                        tags$span(style = "font-weight: 700; color: #5c4a72; font-size: 13px;", i18n_text("Causal Modeling Rigor", "Metodologi Causal Rigorous"))
                      ),
                      tags$p(style = "font-size: 12px; color: #5c4a72; line-height: 1.55;",
                        i18n_text(
                          "Evaluated through panel fixed effects (+3.5% rent/100 listings), Bayesian panel models (\u03B2=-0.31 satisfaction, R\u00B2=0.83), and 51 Seville micro-census tracts to distinguish correlation from causation.",
                          "Dievaluasi melalui panel fixed-effects (+3,5% sewa/100 listing), panel Bayesian (\u03B2=-0,31 kepuasan, R\u00B2=0,83), serta 51 sektor sensus Seville untuk memisahkan korelasi dari kausalitas."
                        )
                      )
                    ),
                    tags$div(
                      tags$div(style = "font-size: 11px; font-weight: 700; color: #0e6251; background: #e8f8f5; padding: 4px 10px; border-radius: 8px; border: 1px solid #a3e4d7; margin-bottom: 8px;",
                        i18n_text("Empirical: Valente (2023) & M\u00EDnguez", "Empiris: Valente (2023) & M\u00EDnguez")
                      ),
                      tags$div(style = "text-align: right;",
                        actionLink("lnk_issue_causal", i18n_text("Descriptive Regression \u279C", "Regresi Deskriptif \u279C"), class = "issue-action-link")
                      )
                    )
                  )
                )
              )
            )
          )
        ),

        # --- SECTION 2: WHY IT MATTERS & KEY FINDINGS ---
        fluidRow(
          column(6,
            bs4Card(
              title       = card_title_custom("\u26A0\uFE0F", "Why This Issue Matters: Systemic Urgency", "Mengapa Masalah Ini Penting: Urgensi Sistemik", show_read_more = TRUE),
              width       = 12,
              solidHeader = TRUE,
              collapsible = TRUE,
              collapsed   = TRUE,
              tags$div(
                style = "display: flex; flex-direction: column; gap: 14px; font-size: 12.8px; color: #5c4a72; line-height: 1.6;",
                tags$div(
                  tags$b(style = "color: #7b68a0;", i18n_text("\U0001F3E1 Housing as a Human Right vs. Liquid Financial Asset:", "\U0001F3E1 Hak atas Hunian vs. Komoditas Finansial Cair:")),
                  tags$p(style = "margin-bottom: 0;",
                    i18n_text(
                      "When housing shifts from fulfilling shelter needs to serving as an algorithmic asset class for international investors, median-wage workers, nurses, teachers, and young families are priced out of their native city, rupturing urban continuity.",
                      "Ketika fungsi rumah bergeser dari pemenuhan kebutuhan dasar hidup menjadi instrumen finansial berbasis platform bagi investor global, pekerja bergaji standar, guru, tenaga kesehatan, dan keluarga muda tersingkir dari kotanya sendiri."
                    )
                  )
                ),
                tags$div(
                  tags$b(style = "color: #7b68a0;", i18n_text("\U0001F465 Destruction of Social Cohesion & Community Life:", "\U0001F465 Erosi Kohesi Sosial & Jaringan Komunitas Warga:")),
                  tags$p(style = "margin-bottom: 0;",
                    i18n_text(
                      "Tourist gentrification replaces grocery stores, local bakeries, and community centers with souvenir shops and transient entertainment. Neighbors turn into strangers, and the social safety nets that sustain vulnerable elderly populations collapse.",
                      "Gentrifikasi wisata menggantikan pasar tradisional, toko kelontong, dan ruang publik dengan toko suvenir serta bar turis. Ikatan bertetangga lenyap, dan jaringan keselamatan sosial yang menopang lansia menjadi lumpuh."
                    )
                  )
                ),
                tags$div(
                  tags$b(style = "color: #7b68a0;", i18n_text("\U0001F30D Global Precedent for Metropolitan Cities:", "\U0001F30D Preseden Global bagi Kota-Kota Metropolitan Dunia:")),
                  tags$p(style = "margin-bottom: 0;",
                    i18n_text(
                      "Barcelona serves as a global bellwether. The regulatory battles, civic friction, and market distortions observed here provide critical diagnostic lessons for cities like Amsterdam, Lisbon, Paris, London, and New York.",
                      "Barcelona adalah cerminan krisis global. Dinamika regulasi, gesekan sosial, dan distorsi pasar di Barcelona memberikan pelajaran berharga bagi kota-kota dunia lainnya seperti Amsterdam, Lisbon, Paris, hingga New York."
                    )
                  )
                )
              )
            )
          ),
          column(6,
            bs4Card(
              title       = card_title_custom("\U0001F6E1\uFE0F", "Key Findings: Policy Responses & Solution Pathways", "Inti Temuan: Respon Kebijakan & Muara Solusi", show_read_more = TRUE),
              width       = 12,
              solidHeader = TRUE,
              collapsible = TRUE,
              collapsed   = TRUE,
              tags$div(
                style = "display: flex; flex-direction: column; gap: 14px; font-size: 12.8px; color: #5c4a72; line-height: 1.6;",
                tags$div(
                  tags$b(style = "color: #0f766e;", i18n_text("\U0001F4DC Pioneering Zoning Intervention: PEUAT Moratorium:", "\U0001F4DC Regulasi Zonasi Perintis: Moratorium PEUAT:")),
                  tags$p(style = "margin-bottom: 0;",
                    i18n_text(
                      "Barcelona instituted the pioneering PEUAT urban plan, dividing the city into 4 zones and decreeing a zero-growth moratorium in Zone 1 (Ciutat Vella/Eixample). The policy successfully sanctioned and shut down over 9,600 unlicensed tourist apartments.",
                      "Pemkot Barcelona memberlakukan zonasi tata ruang khusus PEUAT yang membagi kota menjadi 4 zona dan membekukan izin baru di Zona 1 (Ciutat Vella). Kebijakan ini berhasil menertibkan dan menutup lebih dari 9.600 listing ilegal."
                    )
                  )
                ),
                tags$div(
                  tags$b(style = "color: #0f766e;", i18n_text("\U0001F91D Municipal Anti-Eviction UCER & Grassroots PAH Resistance:", "\U0001F91D Unit Anti-Eksklusi UCER & Pertahanan Warga PAH:")),
                  tags$p(style = "margin-bottom: 0;",
                    i18n_text(
                      "The city's UCER emergency exclusion unit intervened in 4,945 vulnerable tenant cases (2015\u201317), while grassroots civil movement PAH achieved an extraordinary 91.3% resolution rate defending tenants facing imminent eviction.",
                      "Unit reaksi cepat Pemkot (UCER) mengintervensi 4.945 kasus kerentanan hunian (2015\u201317), sedangkan gerakan masyarakat sipil PAH mencapai tingkat resolusi luar biasa sebesar 91,3% dalam membela warga dari penggusuran."
                    )
                  )
                ),
                tags$div(
                  tags$b(style = "color: #0f766e;", i18n_text("\U0001F3AF Transforming Empirical Evidence into Solution Opportunities:", "\U0001F3AF Mengubah Temuan Empiris Menjadi Solusi & Peluang Bisnis:")),
                  tags$p(style = "margin-bottom: 0;",
                    i18n_text(
                      "Rather than stopping at critique, the data uncovers tangible pathways: predictive spatial risk analytics (GRA SaaS) and 7 sustainable PropTech/CivicTech business opportunities with an estimated TAM of \u20AC200M+ across Europe.",
                      "Tidak berhenti pada diagnosis krisis, data empiris ini membuka jalan bagi instrumen analitik risiko gentrifikasi (GRA SaaS) dan 7 peluang bisnis/kebijakan bernilai pasar (TAM) \u20AC200M+ di sektor hunian etis dan terjangkau."
                    )
                  )
                )
              )
            )
          )
        ),

        # --- SECTION 3: NAVIGATION GUIDE TO THE 7 MODULES ---
        fluidRow(
          column(12,
            bs4Card(
              title       = card_title_custom("\U0001F9ED", "Interactive Navigation Guide: 7 Core Analytical Modules", "Panduan Navigasi Lengkap: 7 Modul Analisis Utama", show_read_more = TRUE),
              width       = 12,
              solidHeader = TRUE,
              collapsible = TRUE,
              collapsed   = TRUE,
              tags$p(
                style = "color: #5c4a72; font-size: 13.5px; margin-bottom: 18px;",
                i18n_text(
                  "Explore the dashboard based on your analytical needs. Click any card's button below to jump directly to that module:",
                  "Jelajahi dashboard sesuai kebutuhan analisis Anda. Klik tombol pada kartu di bawah ini untuk langsung menuju modul yang dituju:"
                )
              ),
              fluidRow(
                column(3,
                  tags$div(
                    class = "home-nav-card",
                    tags$div(
                      tags$div(style = "display: flex; justify-content: space-between; align-items: flex-start; margin-bottom: 8px;",
                        tags$span(style = "font-size: 24px;", "\U0001F4CA"),
                        tags$span(class = "badge badge-gold", i18n_text("Tab 1", "Tab 1"))
                      ),
                      tags$div(style = "font-weight: 700; color: #5c4a72; font-size: 13.5px; margin-bottom: 6px;",
                        i18n_text("Executive Overview", "Ringkasan Eksekutif")
                      ),
                      tags$p(style = "font-size: 11.8px; color: #5c4a72; line-height: 1.5; opacity: 0.88; margin-bottom: 0;",
                        i18n_text(
                          "Global revenue benchmark (Barcelona, NYC, LA, Paris) under occupancy sliders and longitudinal panel comparison between Amsterdam & Barcelona.",
                          "Benchmark rasio pendapatan Airbnb vs sewa lokal di 4 kota dunia serta perbandingan tren panel Amsterdam vs Barcelona."
                        )
                      )
                    ),
                    actionButton("btn_nav_overview", i18n_text("Open Overview \u279C", "Buka Ringkasan \u279C"), class = "btn-nav-jump", onclick = "$('[data-value=tab_overview]').click();")
                  )
                ),
                column(3,
                  tags$div(
                    class = "home-nav-card",
                    tags$div(
                      tags$div(style = "display: flex; justify-content: space-between; align-items: flex-start; margin-bottom: 8px;",
                        tags$span(style = "font-size: 24px;", "\U0001F39B\uFE0F"),
                        tags$span(class = "badge badge-violet", i18n_text("Tab 2", "Tab 2"))
                      ),
                      tags$div(style = "font-weight: 700; color: #5c4a72; font-size: 13.5px; margin-bottom: 6px;",
                        i18n_text("Econometric Simulator", "Simulator Ekonometrika")
                      ),
                      tags$p(style = "font-size: 11.8px; color: #5c4a72; line-height: 1.5; opacity: 0.88; margin-bottom: 0;",
                        i18n_text(
                          "Simulate rent increases, property transaction spikes, and resident household decline using Garcia-L\u00F3pez (2020) causal econometric coefficients.",
                          "Simulasikan proyeksi kenaikan sewa, lonjakan harga beli, dan pergeseran rumah tangga berbasis koefisien ekonometrika Garcia-L\u00F3pez (2020)."
                        )
                      )
                    ),
                    actionButton("btn_nav_ekon", i18n_text("Open Simulator \u279C", "Buka Simulator \u279C"), class = "btn-nav-jump", onclick = "$('[data-value=tab_ekon]').click();")
                  )
                ),
                column(3,
                  tags$div(
                    class = "home-nav-card",
                    tags$div(
                      tags$div(style = "display: flex; justify-content: space-between; align-items: flex-start; margin-bottom: 8px;",
                        tags$span(style = "font-size: 24px;", "\u2696\uFE0F"),
                        tags$span(class = "badge badge-rose", i18n_text("Tab 3", "Tab 3"))
                      ),
                      tags$div(style = "font-weight: 700; color: #5c4a72; font-size: 13.5px; margin-bottom: 6px;",
                        i18n_text("Eviction Crisis & PEUAT", "Krisis Penggusuran & PEUAT")
                      ),
                      tags$p(style = "font-size: 11.8px; color: #5c4a72; line-height: 1.5; opacity: 0.88; margin-bottom: 0;",
                        i18n_text(
                          "Spain eviction trend series, UCER & PAH resolution rates, Barri G\u00F2tic displacement survey, and PEUAT zoning policy impact evaluation.",
                          "Tren penggusuran Spanyol, efektivitas penanganan kasus PAH & UCER, survei warga Barri G\u00F2tic, serta evaluasi kebijakan zonasi PEUAT."
                        )
                      )
                    ),
                    actionButton("btn_nav_penggusuran", i18n_text("Open Evictions & PEUAT \u279C", "Buka Krisis & PEUAT \u279C"), class = "btn-nav-jump", onclick = "$('[data-value=tab_penggusuran]').click();")
                  )
                ),
                column(3,
                  tags$div(
                    class = "home-nav-card",
                    tags$div(
                      tags$div(style = "display: flex; justify-content: space-between; align-items: flex-start; margin-bottom: 8px;",
                        tags$span(style = "font-size: 24px;", "\U0001F5FA\uFE0F"),
                        tags$span(class = "badge badge-gold", i18n_text("Tab 4", "Tab 4"))
                      ),
                      tags$div(style = "font-weight: 700; color: #5c4a72; font-size: 13.5px; margin-bottom: 6px;",
                        i18n_text("Spatial Vulnerability Lab", "Lab Kerentanan Spasial")
                      ),
                      tags$p(style = "font-size: 11.8px; color: #5c4a72; line-height: 1.5; opacity: 0.88; margin-bottom: 0;",
                        i18n_text(
                          "Interactive bubble plots of 51 Seville census tracts filtering tourism density vs unemployment and population evolution, plus hotel ROE metrics.",
                          "Plot gelembung 51 census tracts Seville (kepadatan wisata vs pengangguran dan evolusi populasi) serta analisis ROE sektor hotel per bintang."
                        )
                      )
                    ),
                    actionButton("btn_nav_kerentanan", i18n_text("Open Spatial Lab \u279C", "Buka Lab Spasial \u279C"), class = "btn-nav-jump", onclick = "$('[data-value=tab_kerentanan]').click();")
                  )
                )
              ),
              tags$br(),
              fluidRow(
                column(4,
                  tags$div(
                    class = "home-nav-card",
                    tags$div(
                      tags$div(style = "display: flex; justify-content: space-between; align-items: flex-start; margin-bottom: 8px;",
                        tags$span(style = "font-size: 24px;", "\U0001F4C8"),
                        tags$span(class = "badge badge-rose", i18n_text("Tab 5", "Tab 5"))
                      ),
                      tags$div(style = "font-weight: 700; color: #5c4a72; font-size: 13.5px; margin-bottom: 6px;",
                        i18n_text("Descriptive Regression", "Regresi Deskriptif")
                      ),
                      tags$p(style = "font-size: 11.8px; color: #5c4a72; line-height: 1.5; opacity: 0.88; margin-bottom: 0;",
                        i18n_text(
                          "Formulate custom OLS regression models with automated numeric filtering, fitted residual diagnostics, and horizontal correlation heatmaps.",
                          "Jalankan regresi OLS deskriptif mandiri dengan validasi variabel X\u2260Y, diagnostik residual, dan matriks korelasi bersih horizontal."
                        )
                      )
                    ),
                    actionButton("btn_nav_regression", i18n_text("Open Regression \u279C", "Buka Regresi \u279C"), class = "btn-nav-jump", onclick = "$('[data-value=tab_regression]').click();")
                  )
                ),
                column(4,
                  tags$div(
                    class = "home-nav-card",
                    tags$div(
                      tags$div(style = "display: flex; justify-content: space-between; align-items: flex-start; margin-bottom: 8px;",
                        tags$span(style = "font-size: 24px;", "\U0001F4A1"),
                        tags$span(class = "badge badge-gold", i18n_text("Tab 6", "Tab 6"))
                      ),
                      tags$div(style = "font-weight: 700; color: #5c4a72; font-size: 13.5px; margin-bottom: 6px;",
                        i18n_text("Business Opportunities", "Peluang Bisnis")
                      ),
                      tags$p(style = "font-size: 11.8px; color: #5c4a72; line-height: 1.5; opacity: 0.88; margin-bottom: 0;",
                        i18n_text(
                          "Explore 7 sustainable PropTech, LegalTech & CivicTech opportunities with clear distinction between Empirical Baseline and Projected Market Sizing (\u20AC200M+).",
                          "Kaji 7 model inisiatif bisnis berkelanjutan & PropTech dengan pembedaan jelas antara Baseline Empiris (jurnal) dan Proyeksi Pasar (TAM \u20AC200M+)."
                        )
                      )
                    ),
                    actionButton("btn_nav_business", i18n_text("Open Opportunities \u279C", "Buka Peluang Bisnis \u279C"), class = "btn-nav-jump", onclick = "$('[data-value=tab_business]').click();")
                  )
                ),
                column(4,
                  tags$div(
                    class = "home-nav-card",
                    tags$div(
                      tags$div(style = "display: flex; justify-content: space-between; align-items: flex-start; margin-bottom: 8px;",
                        tags$span(style = "font-size: 24px;", "\U0001F4BE"),
                        tags$span(class = "badge badge-violet", i18n_text("Tab 7", "Tab 7"))
                      ),
                      tags$div(style = "font-weight: 700; color: #5c4a72; font-size: 13.5px; margin-bottom: 6px;",
                        i18n_text("Data Exploration & Download", "Eksplorasi Data & Unduh")
                      ),
                      tags$p(style = "font-size: 11.8px; color: #5c4a72; line-height: 1.5; opacity: 0.88; margin-bottom: 0;",
                        i18n_text(
                          "Browse, paginate, and directly download all 10 raw CSV datasets with detailed academic journal citations and metadata definitions.",
                          "Telusuri tabel interaktif, telaah metadata 10 sumber jurnal ilmiah, dan unduh dataset CSV primer secara langsung."
                        )
                      )
                    ),
                    actionButton("btn_nav_eksplorasi", i18n_text("Open Data Explorer \u279C", "Buka Eksplorasi Data \u279C"), class = "btn-nav-jump", onclick = "$('[data-value=tab_eksplorasi]').click();")
                  )
                )
              )
            )
          )
        ),

        # --- QUICK START BOTTOM CALLOUT ---
        tags$div(
          style = "background: linear-gradient(135deg, rgba(255,255,255,0.92) 0%, rgba(245,240,255,0.95) 100%);
                   border-radius: 18px; padding: 22px 28px; border: 1px solid rgba(232, 223, 245, 0.85);
                   box-shadow: 0 6px 22px rgba(92, 74, 114, 0.06); display: flex; justify-content: space-between;
                   align-items: center; flex-wrap: wrap; gap: 16px; margin-bottom: 22px;",
          tags$div(
            tags$h5(style = "color: #5c4a72; font-weight: 700; margin-bottom: 4px;",
              i18n_text("Ready to dive into the data?", "Siap memulai penelusuran data?")
            ),
            tags$p(style = "color: #8b7fa8; font-size: 12.5px; margin-bottom: 0;",
              i18n_text(
                "Start with the Executive Overview to view global city comparisons and longitudinal trends.",
                "Mulai dari Ringkasan Eksekutif untuk melihat komparasi makro kota dunia dan tren longitudinal."
              )
            )
          ),
          actionButton(
            "btn_start_explore_bottom",
            i18n_text("Go to Tab 1: Executive Overview \u279C", "Masuk ke Tab 1: Ringkasan Eksekutif \u279C"),
            class = "btn-hero-primary",
            onclick = "$('[data-value=tab_overview]').click();"
          )
        ),

        # --- ACADEMIC DATA SOURCES FOOTER CARD (10 JOURNAL REFERENCES) ---
        fluidRow(
          column(12,
            bs4Card(
              title       = card_title_custom("\U0001F4DA", "Data Sources & Academic Journal References (10 Empirical Studies)", "Sumber Data & Referensi Jurnal Akademik (10 Studi Empiris)", show_read_more = TRUE),
              width       = 12,
              solidHeader = TRUE,
              collapsible = TRUE,
              collapsed   = TRUE,
              tags$div(
                style = "font-size: 12.2px; color: #5c4a72; line-height: 1.7;",
                fluidRow(
                  column(6,
                    tags$ol(
                      style = "padding-left: 18px; margin-bottom: 0;",
                      tags$li(tags$b("Valente et al. (2023)"), " \u2014 ", tags$i("Cities"), ": ", i18n_text("Amsterdam (92 neighborhoods) & Barcelona (73 BSAs) longitudinal panel (2017 & 2019).", "Panel longitudinal Amsterdam (92 lingkungan) & Barcelona (73 BSA) (2017 & 2019).")),
                      tags$li(tags$b("Garcia-L\u00F3pez et al. (2020)"), " \u2014 ", tags$i("Journal of Urban Economics"), ": ", i18n_text("Global city Airbnb vs long-term rent comparison (Barcelona, NYC, LA, Paris).", "Perbandingan pendapatan Airbnb vs sewa jangka panjang di 4 kota global.")),
                      tags$li(tags$b("Garcia-L\u00F3pez et al. (2020)"), " \u2014 ", tags$i("Journal of Urban Economics"), ": ", i18n_text("Barcelona BSA statistics (All BSAs vs Top-Decile Airbnb areas, 2012\u20132016).", "Statistik BSA Barcelona (Seluruh BSA vs Desil Teratas Airbnb, 2012\u20132016).")),
                      tags$li(tags$b("Garcia-L\u00F3pez et al. (2020) & Valente et al. (2023)"), " \u2014 ", i18n_text("Causal fixed-effects & Bayesian panel econometric impact estimates.", "Estimasi dampak ekonometrika kausal fixed-effects & panel Bayesian.")),
                      tags$li(tags$b("Gabriele D'Adda / CGPJ (2013\u20132018)"), " \u2014 ", i18n_text("Official Spanish judiciary eviction series (rent vs mortgage defaults).", "Tren resmi penggusuran peradilan Spanyol (sengketa sewa vs hipotek)."))
                    )
                  ),
                  column(6,
                    tags$ol(
                      start = 6,
                      style = "padding-left: 18px; margin-bottom: 0;",
                      tags$li(tags$b("Gabriele D'Adda (2015\u20132019)"), " \u2014 ", i18n_text("Housing crisis interventions: Barcelona UCER, Consorci & PAH Stop Desahucios.", "Efektivitas intervensi krisis hunian: UCER Pemkot, Consorci & PAH Barcelona.")),
                      tags$li(tags$b("Cocola-Gant (2015, 2016) & Cocola-Gant & Lopez-Gay (2020)"), " \u2014 ", tags$i("Urban Studies / RC21"), ": ", i18n_text("Barri G\u00F2tic demographic displacement & resident relocation survey (N=220).", "Depopulasi demografis Barri G\u00F2tic & survei alasan relokasi warga (N=220).")),
                      tags$li(tags$b("Blanco-Romero et al. (2018)"), " \u2014 ", tags$i("Sustainability"), ": ", i18n_text("Barcelona rental bubble & PEUAT tourist accommodation zoning moratorium.", "Gelembung sewa Barcelona & evaluasi moratorium zonasi akomodasi wisata PEUAT.")),
                      tags$li(tags$b("Aznar et al. (2017)"), " \u2014 ", tags$i("Intangible Capital"), ": ", i18n_text("Barcelona hotel sector ROE & revenue performance by star rating (2008\u20132013).", "Performa ROE & pendapatan sektor hotel Barcelona per kelas bintang (2008\u20132013).")),
                      tags$li(tags$b("M\u00EDnguez et al. (2019) & Russo & Quaglieri (2016)"), " \u2014 ", tags$i("Sustainability"), ": ", i18n_text("51 Seville census tracts socio-spatial vulnerability & ethical collaborative tourism.", "Kerentanan sosio-spasial 51 census tracts Seville & pariwisata etis kolaboratif."))
                    )
                  )
                ),
                tags$hr(style = "border-color: #f0eaf8; margin: 14px 0 10px 0;"),
                tags$div(
                  style = "display: flex; justify-content: space-between; align-items: center; flex-wrap: wrap; gap: 10px;",
                  tags$span(style = "color: #8b7fa8; font-size: 11.5px;",
                    i18n_text("All 10 datasets are available for direct inspection and CSV download in Tab 7 (Data Exploration & Download).", "Seluruh 10 dataset tersedia untuk inspeksi interaktif dan unduhan CSV di Tab 7 (Eksplorasi Data & Unduh).")
                  ),
                  tags$span(
                    style = "background: linear-gradient(135deg,#f5f0ff,#fdf8f5); border-radius: 10px; padding: 5px 12px; border: 1px solid #e8dff5; color: #9b8ec4; font-size: 11px; font-weight: 700;",
                    "\u273F GentriDash Barcelona \u2014 Soft Sakura Edition v3.0"
                  )
                )
              )
            )
          )
        )
      ),

      # ===========================================================================
      # TAB 1: EXECUTIVE OVERVIEW & CITY COMPARISON
      # ===========================================================================
      bs4TabItem(
        tabName = "tab_overview",

        # --- Row 1: 4 Value Boxes ---
        fluidRow(
          bs4ValueBox(
            value    = "16,951",
            subtitle = i18n_text("Airbnb Listings in Barcelona (2015)", "Listing Airbnb di Barcelona (2015)"),
            icon     = tags$i("\U0001F3E0", style = "font-style:normal; font-size: 50px; opacity: 0.35;"),
            color    = "danger",
            footer   = tags$small(i18n_text("2.06% of total housing \u2013 highest in Europe", "2,06% dari total perumahan \u2013 tertinggi di Eropa"), style = "color:#5a1a22; font-weight:700;"),
            width    = 3
          ),
          bs4ValueBox(
            value    = "17,841",
            subtitle = i18n_text("Total Evictions in Barcelona (2013\u20132018)", "Total Penggusuran di Barcelona (2013\u20132018)"),
            icon     = tags$i("\U0001F6AA", style = "font-style:normal; font-size: 50px; opacity: 0.35;"),
            color    = "warning",
            footer   = tags$small(i18n_text("83% rent-related (CGPJ)", "83% terkait kasus sewa (CGPJ)"), style = "color:#5a3c0a; font-weight:700;"),
            width    = 3
          ),
          bs4ValueBox(
            value    = "+3.5%",
            subtitle = i18n_text("Rent Increase per 100 Airbnb Listings", "Kenaikan Sewa per 100 Listing Airbnb"),
            icon     = tags$i("\U0001F4C8", style = "font-style:normal; font-size: 50px; opacity: 0.35;"),
            color    = "teal",
            footer   = tags$small(i18n_text("Panel Fixed Effects Baseline \u2013 Garcia-Lopez et al. (2020)", "Baseline Panel Fixed Effects \u2013 Garcia-Lopez et al. (2020)"), style = "color:#15483e; font-weight:700;"),
            width    = 3
          ),
          bs4ValueBox(
            value    = "-0.31",
            subtitle = i18n_text("Airbnb Effect on Housing Stability (\u03B2 std)", "Pengaruh Airbnb thd Stabilitas Hunian (\u03B2 std)"),
            icon     = tags$i("\U0001F4C9", style = "font-style:normal; font-size: 50px; opacity: 0.35;"),
            color    = "navy",
            footer   = tags$small(i18n_text("Bayesian Panel Model R\u00B2=0.83 \u2013 Valente et al. (2023)", "Model Panel Bayesian R\u00B2=0,83 \u2013 Valente et al. (2023)"), style = "color:#ccd6f6;"),
            width    = 3
          )
        ),

        # --- Row 2: Slider & Airbnb Revenue ---
        fluidRow(
          bs4Card(
            title      = card_title_custom("\U0001F39B\uFE0F", "Slider 1 \u2014 Airbnb Monthly Revenue vs Local Rent Simulation", "Slider 1 \u2014 Simulasi Pendapatan Bulanan Airbnb vs Sewa Lokal"),
            width      = 12,
            solidHeader = TRUE,
            collapsible = TRUE,
            fluidRow(
              column(4,
                uiOutput("slider_hari_occ_ui"),
                tags$div(
                  class = "interp-box",
                  tags$div(class = "interp-title", i18n_text("\U0001F4A1 Real-Time Interpretation", "\U0001F4A1 Interpretasi Real-Time")),
                  uiOutput("interp_pendapatan")
                )
              ),
              column(8,
                shinycssloaders::withSpinner(plotlyOutput("plot_pendapatan_kota", height = "360px"), type = 4, color = clr_azure)
              )
            )
          )
        ),

        # --- Row 3: Panel Amsterdam vs Barcelona ---
        fluidRow(
          bs4Card(
            title       = card_title_custom("\U0001F3D9\uFE0F", "Amsterdam vs Barcelona Panel Comparison (2017 & 2019)", "Perbandingan Panel Amsterdam vs Barcelona (2017 & 2019)"),
            width       = 12,
            solidHeader = TRUE,
            collapsible = TRUE,
            fluidRow(
              column(3,
                selectInput(
                  "sel_variabel_panel",
                  label   = "\U0001F4CA Select Variable:",
                  choices = c(
                    "Monthly Rent (EUR)"                  = "harga_sewa_bulanan_eur",
                    "Airbnb Listings per 1,000 Housing"   = "listing_airbnb_per_1000_hunian",
                    "House Price per m\u00B2 (EUR)"       = "harga_rumah_per_m2_eur",
                    "Neighborhood Satisfaction (1-10)"    = "kepuasan_lingkungan_skala_1_10",
                    "New Arrivals per 1,000 Residents"    = "pendatang_baru_per_1000_penduduk",
                    "Internal Migration per 1,000 Res."   = "perpindahan_internal_per_1000_penduduk"
                  )
                ),
                tags$div(
                  class = "interp-box",
                  style = "margin-top:10px;",
                  tags$div(class = "interp-title", i18n_text("\U0001F4CC Panel Notes", "\U0001F4CC Catatan Panel")),
                  tags$p(style = "font-size:12.5px;",
                    i18n_text(
                      "Panel data 2017 & 2019 covers 92 Amsterdam neighborhoods and 73 Barcelona BSAs. The Bayesian model shows the Airbnb effect on housing stability is stronger in Barcelona (\u03B2 = -0.31) than in Amsterdam (\u03B2 = -0.18).",
                      "Data panel 2017 & 2019 mencakup 92 lingkungan di Amsterdam dan 73 BSA Barcelona. Model Bayesian menunjukkan pengaruh Airbnb terhadap stabilitas hunian lebih kuat di Barcelona (\u03B2 = -0,31) dibandingkan Amsterdam (\u03B2 = -0,18)."
                    )
                  )
                )
              ),
              column(9,
                shinycssloaders::withSpinner(
                  plotlyOutput("plot_panel_amst_bcn", height = "400px"),
                  type = 4, color = clr_azure
                )
              )
            )
          )
        ),

        # --- Row 4: Cross-City Comparative Framework & Rationale ---
        fluidRow(
          bs4Card(
            title       = card_title_custom("\U0001F310", "Cross-City Comparative Framework: Why Amsterdam, Spain & Seville?", "Kerangka Perbandingan Lintas Kota: Mengapa Amsterdam, Spanyol & Seville?"),
            width       = 12,
            solidHeader = TRUE,
            collapsible = TRUE,
            fluidRow(
              column(4,
                tags$div(
                  class = "interp-box", style = "margin-top:0; height:100%; border-left: 4px solid #7ec8b8;",
                  tags$div(class = "interp-title", style = "color: #15483e;",
                    tags$span("\U0001F3D9\uFE0F"),
                    i18n_text("1. Amsterdam Panel (Regulatory Benchmark)", "1. Panel Amsterdam (Tolok Ukur Regulasi)")
                  ),
                  tags$p(style = "font-size:12px; margin-bottom:4px;",
                    i18n_text(
                      "Serves as an empirical benchmark of a Western European peer with strict STR caps (30-day limit). Comparing 92 Amsterdam neighborhoods and 73 Barcelona BSAs highlights that Barcelona experienced steeper housing instability (\u03B2 = -0.31 vs -0.18) due to higher tourist pressure and lower public housing stock.",
                      "Berfungsi sebagai tolok ukur komparatif kota metropolitan Eropa Barat dengan regulasi ketat (batas 30 hari/tahun). Membandingkan 92 lingkungan Amsterdam dan 73 BSA Barcelona membuktikan bahwa Barcelona mengalami instabilitas hunian yang lebih parah (\u03B2 = -0,31 vs -0,18) akibat penetrasi wisata lebih masif dan minimnya perumahan sosial."
                    )
                  )
                )
              ),
              column(4,
                tags$div(
                  class = "interp-box", style = "margin-top:0; height:100%; border-left: 4px solid #f4a0aa;",
                  tags$div(class = "interp-title", style = "color: #6b2a35;",
                    tags$span("\u2696\uFE0F"),
                    i18n_text("2. Spain National Trends (Macro Context)", "2. Tren Spanyol Nasional (Konteks Makro)")
                  ),
                  tags$p(style = "font-size:12px; margin-bottom:4px;",
                    i18n_text(
                      "Captures the macro structural shift across Spain (CGPJ 2013-2018): post-2008 mortgage defaults transitioned into an urban rental crisis (83% of Barcelona evictions are rent-driven). This proves Barcelona's crisis was not isolated, but rather the epicenter of nationwide rental displacement.",
                      "Menangkap pergeseran struktural makro Spanyol (CGPJ 2013-2018): pasca krisis 2008, gagal bayar hipotek perbankan bergeser menjadi krisis sewa perkotaan (83% penggusuran Barcelona terkait sewa). Ini menegaskan krisis Barcelona adalah episentrum pergeseran sistemik pasar hunian nasional."
                    )
                  )
                )
              ),
              column(4,
                tags$div(
                  class = "interp-box", style = "margin-top:0; height:100%; border-left: 4px solid #9b8ec4;",
                  tags$div(class = "interp-title", style = "color: #3d2b56;",
                    tags$span("\U0001F5FA\uFE0F"),
                    i18n_text("3. Seville 51 Tracts (Spatial Cross-Validation)", "3. 51 Tracts Seville (Validasi Silang Spasial)")
                  ),
                  tags$p(style = "font-size:12px; margin-bottom:4px;",
                    i18n_text(
                      "Provides micro-level spatial econometric cross-validation in a peer historic Southern Spanish destination (Minguez et al., 2019). It demonstrates that tourism rental profitability gap (up to 200%) directly correlates with depopulation in central historic zones, corroborating Barcelona's Barri G\u00F2tic dynamics.",
                      "Memberikan validasi silang ekonometrika spasial tingkat mikro pada destinasi kota bersejarah Spanyol Selatan (Minguez et al., 2019). Membuktikan bahwa gap profitabilitas sewa wisata (hingga 200%) secara langsung memicu depopulasi di pusat kota bersejarah, menguatkan temuan di Barri G\u00F2tic Barcelona."
                    )
                  )
                )
              )
            )
          )
        )
      ),

      # ===========================================================================
      # TAB 2: ECONOMETRIC HOUSING MARKET SIMULATOR
      # ===========================================================================
      bs4TabItem(
        tabName = "tab_ekon",

        fluidRow(
          bs4Card(
            title       = card_title_custom("\U0001F9EE", "Econometric Simulator Control Panel", "Panel Kontrol Simulator Ekonometrika"),
            width       = 4,
            solidHeader = TRUE,
            collapsible = FALSE,

            uiOutput("slider_listing_ui"),
            tags$hr(style = "border-color: #eee;"),
            uiOutput("slider_sewa_awal_ui"),
            tags$hr(style = "border-color: #eee;"),
            tags$div(
              class = "interp-box",
              tags$div(class = "interp-title", i18n_text("\U0001F4D0 Calculation Formula", "\U0001F4D0 Formula Perhitungan")),
              tags$p(style = "font-size:12px; margin-bottom:4px;",
                     i18n_text("Based on Garcia-Lopez et al. (2020):", "Berdasarkan Garcia-Lopez et al. (2020):")),
              tags$ul(style = "font-size:12px; padding-left: 18px; margin:0;",
                tags$li(i18n_text("Rent: +3.5% per 100 listings", "Sewa: +3,5% per 100 listing")),
                tags$li(i18n_text("Transaction Price: +8.5% per 100 listings", "Harga Transaksi: +8,5% per 100 listing")),
                tags$li(i18n_text("Listing Price: +6.8% per 100 listings", "Harga Iklan: +6,8% per 100 listing")),
                tags$li(i18n_text("Households: -2.4% per 100 listings", "Rumah Tangga Warga: -2,4% per 100 listing"))
              )
            ),
            tags$div(
              class = "interp-box",
              style = "margin-top: 10px;",
              tags$div(class = "interp-title", i18n_text("\U0001F4A1 Real-Time Simulation Results", "\U0001F4A1 Hasil Simulasi Real-Time")),
              uiOutput("interp_ekon")
            )
          ),

          bs4Card(
            title       = card_title_custom(
              "\U0001F4CA",
              "Econometric Impact Projections",
              "Proyeksi Dampak Ekonometrika",
              en_tip = "<b>Model Assumptions:</b> Linear elasticity baseline from Garcia-L\u00F3pez et al. (2020) IV/panel fixed-effects across Barcelona BSAs (df03/df04). Assumes ceteris paribus; household decline bounded at -100%.",
              id_tip = "<b>Asumsi Model:</b> Elastisitas linier dari panel fixed-effects / IV Garcia-L\u00F3pez et al. (2020) pada BSA Barcelona (df03/df04). Asumsi ceteris paribus; penurunan rumah tangga dibatasi hingga -100%."
            ),
            width       = 8,
            solidHeader = TRUE,
            collapsible = FALSE,
            uiOutput("ekon_dynamic_insight"),
            shinycssloaders::withSpinner(plotlyOutput("plot_dampak_ekon", height = "270px"), type = 4, color = clr_azure),
            tags$hr(style = "border-color: #eee; margin: 8px 0;"),
            shinycssloaders::withSpinner(plotlyOutput("plot_bsa_compare", height = "290px"), type = 4, color = clr_azure)
          )
        ),

        fluidRow(
          bs4Card(
            title       = card_title_custom("\U0001F4CB", "Econometric Impact Estimates Table (All Models)", "Tabel Estimasi Dampak Ekonometrika (Semua Model)"),
            width       = 12,
            solidHeader = TRUE,
            collapsible = TRUE,
            DTOutput("dt_ekon")
          )
        )
      ),

      # ===========================================================================
      # TAB 3: EVICTION CRISIS, BARRI GOTIC & PEUAT POLICY
      # ===========================================================================
      bs4TabItem(
        tabName = "tab_penggusuran",

        fluidRow(
          bs4Card(
            title       = card_title_custom("\U0001F5D3\uFE0F", "Slider 4 \u2014 Spain Eviction Year Range Filter", "Slider 4 \u2014 Filter Rentang Tahun Penggusuran Spanyol"),
            width       = 12,
            solidHeader = TRUE,
            collapsible = TRUE,
            fluidRow(
              column(4,
                uiOutput("slider_tahun_gusuran_ui"),
                tags$div(
                  class = "interp-box",
                  style = "margin-top: 10px;",
                  tags$div(class = "interp-title", i18n_text("\U0001F4CB Trend Interpretation", "\U0001F4CB Interpretasi Tren")),
                  uiOutput("interp_gusuran")
                )
              ),
              column(8,
                shinycssloaders::withSpinner(plotlyOutput("plot_penggusuran_trend", height = "340px"), type = 4, color = clr_azure)
              )
            )
          )
        ),

        fluidRow(
          bs4Card(
            title       = card_title_custom("\U0001F6E1\uFE0F", "PAH & UCER Barcelona Intervention Effectiveness", "Efektivitas Intervensi PAH & UCER Barcelona"),
            width       = 6,
            solidHeader = TRUE,
            collapsible = TRUE,
            shinycssloaders::withSpinner(plotlyOutput("plot_intervensi", height = "320px"), type = 4, color = clr_azure)
          ),
          bs4Card(
            title       = card_title_custom("\U0001F4CD", "Resident Relocation Reasons & Barri G\u00F2tic Demographics", "Alasan Relokasi Warga & Demografi Barri G\u00F2tic"),
            width       = 6,
            solidHeader = TRUE,
            collapsible = TRUE,
            shinycssloaders::withSpinner(plotlyOutput("plot_barri_gotic", height = "360px"), type = 4, color = clr_azure)
          )
        ),

        fluidRow(
          bs4Card(
            title       = card_title_custom("\U0001F4DD", "PEUAT Policy & Barcelona Rent Bubble", "Kebijakan PEUAT & Gelembung Sewa Barcelona"),
            width       = 12,
            solidHeader = TRUE,
            collapsible = TRUE,
            shinycssloaders::withSpinner(plotlyOutput("plot_peuat", height = "380px"), type = 4, color = clr_azure)
          )
        )
      ),

      # ===========================================================================
      # TAB 4: SPATIAL VULNERABILITY LAB & HOTEL SECTOR
      # ===========================================================================
      bs4TabItem(
        tabName = "tab_kerentanan",

        fluidRow(
          bs4Card(
            title       = card_title_custom("\U0001F9EA", "Spatial Vulnerability Filter Panel (51 Census Tracts \u2014 Seville)", "Panel Filter Kerentanan Spasial (51 Census Tracts \u2014 Seville)"),
            width       = 3,
            solidHeader = TRUE,
            collapsible = FALSE,

            uiOutput("slider_profit_ui"),
            uiOutput("slider_pengangguran_ui"),
            uiOutput("slider_kepadatan_ui"),
            tags$hr(style = "border-color: #eee;"),
            tags$div(
              class = "interp-box",
              tags$div(class = "interp-title", i18n_text("\U0001F50D Active Filters", "\U0001F50D Filter Aktif")),
              uiOutput("interp_filter_lab")
            ),
            tags$div(
              class = "interp-box",
              style = "margin-top:10px;",
              tags$div(class = "interp-title", i18n_text("\U0001F4CC About This Data", "\U0001F4CC Tentang Data Ini")),
              tags$p(style = "font-size:12px;",
                i18n_text(
                  "51 census tracts in Seville (Minguez et al., 2019). Bubble size = tourism rental profitability. Color = unemployment rate. X-axis = tourism housing density (%), Y-axis = population evolution (%).",
                  "51 census tracts di Seville (Minguez et al., 2019). Ukuran bubble = profitabilitas sewa wisata. Warna = tingkat pengangguran. Sumbu X = kepadatan hunian wisata (%), Sumbu Y = evolusi populasi (%)."
                )
              )
            )
          ),

          bs4Card(
            title       = card_title_custom("\U0001F5FA\uFE0F", "Bubble Plot \u2014 Spatial Vulnerability of 51 Census Tracts (Seville)", "Plot Gelembung \u2014 Kerentanan Spasial 51 Census Tracts (Seville)"),
            width       = 9,
            solidHeader = TRUE,
            collapsible = FALSE,
            shinycssloaders::withSpinner(plotlyOutput("plot_bubble_kerentanan", height = "480px"), type = 4, color = clr_azure)
          )
        ),

        fluidRow(
          bs4Card(
            title       = card_title_custom("\U0001F3E8", "Hotel ROE Performance by Star Rating \u2014 Barcelona (2008\u20132013)", "Kinerja ROE Hotel Berdasarkan Kategori Bintang \u2014 Barcelona (2008\u20132013)"),
            width       = 12,
            solidHeader = TRUE,
            collapsible = TRUE,
            fluidRow(
              column(7, shinycssloaders::withSpinner(plotlyOutput("plot_hotel_roe", height = "300px"), type = 4, color = clr_azure)),
              column(5, shinycssloaders::withSpinner(plotlyOutput("plot_hotel_pendapatan", height = "300px"), type = 4, color = clr_azure))
            )
          )
        )
      ),

      # ===========================================================================
      # TAB 5: DATA EXPLORATION & CSV DOWNLOAD
      # ===========================================================================
      bs4TabItem(
        tabName = "tab_eksplorasi",

        fluidRow(
          bs4Card(
            title       = card_title_custom("\U0001F4BE", "Data Exploration & Raw Data Download", "Eksplorasi Data & Unduh Data Mentah"),
            width       = 12,
            solidHeader = TRUE,
            collapsible = FALSE,
            tags$div(
              class = "explore-controls-row",
              style = "display: flex; flex-wrap: wrap; align-items: flex-end; gap: 28px;",
              tags$div(
                style = "flex: 1.4 1 250px; min-width: 230px;",
                selectInput(
                  "sel_csv_explore",
                  label   = "\U0001F4C2 Select CSV File:",
                  choices = all_csv_files,
                  width   = "100%"
                )
              ),
              tags$div(
                style = "flex: 1.1 1 220px; min-width: 210px; padding-right: 12px;",
                uiOutput("slider_baris_ui")
              ),
              tags$div(
                class = "explore-btn-group",
                style = "flex: 0 0 auto; display: flex; gap: 10px; flex-wrap: wrap; align-items: center; padding-left: 12px; padding-bottom: 16px;",
                uiOutput("btn_download_ui"),
                uiOutput("btn_download_report_ui")
              ),
              tags$div(
                style = "flex: 0 1 160px; padding-bottom: 16px;",
                uiOutput("info_dataset")
              )
            ),
            tags$hr(style = "border-color: #eee;"),
            DTOutput("dt_explore")
          )
        ),

        fluidRow(
          bs4Card(
            title       = card_title_custom("\U0001F4D6", "Metadata Summary of 10 CSV Files", "Ringkasan Metadata 10 Berkas CSV"),
            width       = 12,
            solidHeader = TRUE,
            collapsible = TRUE,
            DTOutput("dt_metadata")
          )
        )
      ),

      # ===========================================================================
      # TAB 6: DESCRIPTIVE REGRESSION ANALYSIS (NEW)
      # ===========================================================================
      bs4TabItem(
        tabName = "tab_regression",

        fluidRow(
          bs4Card(
            title       = card_title_custom("\u2699\uFE0F", "Regression Settings", "Pengaturan Regresi"),
            width       = 4,
            solidHeader = TRUE,
            collapsible = FALSE,

            selectInput(
              "reg_dataset",
              label = "\U0001F4C1 Select Dataset:",
              choices = c(
                "Seville Census Tracts (df09)" = "df09",
                "Amsterdam vs Barcelona Panel (df01)" = "df01"
              )
            ),
            uiOutput("reg_y_ui"),
            uiOutput("reg_x_ui"),

            tags$hr(style = "border-color: #eee;"),
            tags$div(
              class = "interp-box",
              tags$div(class = "interp-title", i18n_text("\U0001F4D6 How to Use", "\U0001F4D6 Cara Penggunaan")),
              tags$p(style = "font-size:12px;",
                i18n_text("1. Choose a dataset from the dropdown.", "1. Pilih dataset dari pilihan dropdown."),
                tags$br(),
                i18n_text("2. Select dependent variable (Y) & independent variables (X).", "2. Pilih variabel dependen (Y) & independen (X)."),
                tags$br(),
                i18n_text("3. Model, descriptive stats, scatter plot & residuals are generated.", "3. Model, statistik deskriptif, scatter plot & residual dihitung otomatis.")
              )
            ),
            tags$div(
              class = "interp-box",
              style = "margin-top: 10px; border-left: 4px solid #7b68a0;",
              tags$div(class = "interp-title", style = "color: #5c4a72;",
                tags$span("\U0001F52C"),
                i18n_text("Exploratory OLS vs Causal Modeling", "OLS Eksploratif vs Model Kausal")
              ),
              tags$p(style = "font-size: 11.5px; line-height: 1.6; margin: 0;",
                i18n_text(
                  "Note: This module performs an exploratory Ordinary Least Squares (OLS) regression to examine empirical correlations and variance patterns. Unlike the Econometric Simulator (which applies causal panel fixed effects & IV estimations from Garcia-Lopez et al., 2020), this regression is descriptive and observational.",
                  "Catatan: Modul ini menjalankan regresi Ordinary Least Squares (OLS) eksploratif untuk memeriksa korelasi empiris dan pola varians. Berbeda dari Simulator Ekonometrika (yang menerapkan estimasi kausal panel fixed-effects & IV dari Garcia-Lopez et al., 2020), regresi ini bersifat deskriptif dan observasional."
                )
              )
            )
          ),

          bs4Card(
            title       = card_title_custom(
              "\U0001F4C8",
              "Regression Results & Descriptive Statistics",
              "Hasil Regresi & Statistik Deskriptif",
              en_tip = "<b>Specification:</b> Exploratory Ordinary Least Squares (OLS) on numeric columns from df09 (51 Seville census tracts, Minguez et al. 2019) or df01 (Amsterdam-Barcelona panel, Valente et al. 2023). Descriptive association only, not causal.",
              id_tip = "<b>Spesifikasi:</b> Regresi Ordinary Least Squares (OLS) eksploratif pada kolom numerik df09 (51 census tracts Seville, Minguez et al. 2019) atau df01 (panel Amsterdam-Barcelona, Valente et al. 2023). Asosiasi deskriptif, bukan kausal."
            ),
            width       = 8,
            solidHeader = TRUE,
            collapsible = FALSE,

            # Descriptive Statistics Table
            tags$div(class = "section-title", i18n_text("\U0001F4CA Descriptive Statistics", "\U0001F4CA Statistik Deskriptif")),
            DTOutput("dt_desc_stats"),
            tags$hr(style = "border-color: #eee; margin: 12px 0;"),

            # Regression Summary
            tags$div(class = "section-title", i18n_text("\U0001F4D0 Regression Model Summary", "\U0001F4D0 Ringkasan Model Regresi")),
            uiOutput("reg_summary_ui"),
            tags$hr(style = "border-color: #eee; margin: 12px 0;"),

            # Coefficient Table
            tags$div(class = "section-title", i18n_text("\U0001F4CB Coefficient Table", "\U0001F4CB Tabel Koefisien")),
            DTOutput("dt_reg_coef")
          )
        ),

        fluidRow(
          bs4Card(
            title       = card_title_custom("\U0001F4CA", "Scatter Plot with Regression Line", "Scatter Plot dengan Garis Regresi"),
            width       = 6,
            solidHeader = TRUE,
            collapsible = TRUE,
            shinycssloaders::withSpinner(plotlyOutput("plot_regression_scatter", height = "400px"), type = 4, color = clr_azure)
          ),
          bs4Card(
            title       = card_title_custom("\U0001F32C\uFE0F", "Residual Diagnostics", "Diagnostik Residual"),
            width       = 6,
            solidHeader = TRUE,
            collapsible = TRUE,
            shinycssloaders::withSpinner(plotlyOutput("plot_residuals", height = "400px"), type = 4, color = clr_azure)
          )
        ),

        fluidRow(
          bs4Card(
            title       = card_title_custom("\U0001F5FA\uFE0F", "Correlation Matrix", "Matriks Korelasi"),
            width       = 12,
            solidHeader = TRUE,
            collapsible = TRUE,
            shinycssloaders::withSpinner(plotlyOutput("plot_corr_matrix", height = "420px"), type = 4, color = clr_azure)
          )
        )
      ),

      # ===========================================================================
      # TAB 7: BUSINESS OPPORTUNITIES (NEW)
      # ===========================================================================
      bs4TabItem(
        tabName = "tab_business",

        # --- Header ---
        fluidRow(
          column(12,
            tags$div(
              style = "text-align: center; margin-bottom: 20px;",
              tags$h3(style = "color: #5c4a72; font-weight: 800;", i18n_text("\U0001F4A1 Business Opportunities from Gentrification Analysis", "\U0001F4A1 Peluang Bisnis dari Analisis Masalah Gentrifikasi")),
              tags$p(style = "color: #8b7fa8; font-size: 14px; max-width: 700px; margin: 0 auto;",
                i18n_text(
                  "Data-driven business opportunities identified from the analysis of 10 academic journals on Airbnb impact, tourism gentrification, and housing crisis in Barcelona & comparison cities.",
                  "Peluang bisnis berbasis data yang diidentifikasi dari sintesis 10 jurnal akademis mengenai dampak Airbnb, gentrifikasi pariwisata, dan krisis hunian di Barcelona & kota pembanding."
                )
              )
            )
          )
        ),

        # --- Row 1: Key Market Indicators (Empirical Baseline vs Projected Sizing) ---
        fluidRow(
          bs4ValueBox(
            value    = "\u20AC71/night",
            subtitle = tagList(
              tags$span(class = "badge-empirical", i18n_text("\U0001F52C Empirical Baseline", "\U0001F52C Baseline Empiris")),
              tags$br(),
              i18n_text("Avg. Airbnb Rate in Barcelona", "Tarif Rata-rata Airbnb di Barcelona")
            ),
            icon     = tags$i("\U0001F4B6", style = "font-style:normal; font-size: 50px; opacity: 0.35;"),
            color    = "danger",
            footer   = tags$small(i18n_text("vs \u20AC11/day long-term rent (6.5x gap, Garcia-Lopez)", "vs \u20AC11/hari sewa jangka panjang (gap 6,5x, Garcia-Lopez)"), style = "color:#5a1a22; font-weight:700;"),
            width    = 3
          ),
          bs4ValueBox(
            value    = "126%",
            subtitle = tagList(
              tags$span(class = "badge-empirical", i18n_text("\U0001F52C Empirical Baseline", "\U0001F52C Baseline Empiris")),
              tags$br(),
              i18n_text("Tourism Rental Profitability (Seville)", "Profitabilitas Sewa Wisata (Seville)")
            ),
            icon     = tags$i("\U0001F4CA", style = "font-style:normal; font-size: 50px; opacity: 0.35;"),
            color    = "teal",
            footer   = tags$small(i18n_text("2.3x traditional rental baseline (Minguez 2019)", "2,3x sewa tradisional empiris (Minguez 2019)"), style = "color:#15483e; font-weight:700;"),
            width    = 3
          ),
          bs4ValueBox(
            value    = "17,841",
            subtitle = tagList(
              tags$span(class = "badge-empirical", i18n_text("\U0001F52C Empirical Baseline", "\U0001F52C Baseline Empiris")),
              tags$br(),
              i18n_text("Eviction Cases in Spain (2013-18)", "Kasus Penggusuran Spanyol (2013-18)")
            ),
            icon     = tags$i("\U0001F465", style = "font-style:normal; font-size: 50px; opacity: 0.35;"),
            color    = "warning",
            footer   = tags$small(i18n_text("83% rent disputes (CGPJ official court data)", "83% sengketa sewa (Data pengadilan resmi CGPJ)"), style = "color:#5a3c0a; font-weight:700;"),
            width    = 3
          ),
          bs4ValueBox(
            value    = "\u20AC200M+",
            subtitle = tagList(
              tags$span(class = "badge-projected", i18n_text("\U0001F4C8 Projected Market Sizing", "\U0001F4C8 Proyeksi Pasar")),
              tags$br(),
              i18n_text("Est. Mid-Term & PropTech TAM", "Estimasi TAM PropTech & Co-Living")
            ),
            icon     = tags$i("\U0001F3AF", style = "font-style:normal; font-size: 50px; opacity: 0.35;"),
            color    = "navy",
            footer   = tags$small(i18n_text("Projected addressable market from displaced tenant volume", "Proyeksi potensi pasar dari volume warga terdampak"), style = "color:#ccd6f6;"),
            width    = 3
          )
        ),

        # --- Row 2: Business Opportunity Cards ---
        fluidRow(
          bs4Card(
            title       = card_title_custom(
              "\U0001F680",
              "Top Business Opportunities",
              "Peluang Bisnis Unggulan",
              en_tip = "<b>Calculation Assumptions:</b> Combines Empirical Baselines (peer-reviewed metrics from df01\u2013df10) with Projected Market Sizing (TAM \u20AC200M+ estimated from displaced tenant volume, tourist arrivals, and EU SaaS benchmarks).",
              id_tip = "<b>Asumsi Perhitungan:</b> Menggabungkan Baseline Empiris (metrik jurnal df01\u2013df10) dengan Proyeksi Pasar (estimasi TAM \u20AC200M+ dari volume warga terdampak, kunjungan turis, dan benchmark SaaS Eropa)."
            ),
            width       = 12,
            solidHeader = TRUE,
            collapsible = FALSE,

            fluidRow(
              column(6,
                tags$div(class = "biz-card",
                  tags$div(class = "biz-card-title", i18n_text("\U0001F3E0 1. Affordable Co-Living & Mid-Term Rental Platform", "\U0001F3E0 1. Platform Co-Living & Sewa Jangka Menengah Terjangkau")),
                  tags$div(class = "biz-card-subtitle", i18n_text("PropTech \u2022 Housing \u2022 Platform", "PropTech \u2022 Perumahan \u2022 Platform")),
                  tags$div(class = "biz-card-body",
                    tags$div(style = "margin-bottom:6px;",
                      tags$span(class = "badge-empirical", i18n_text("\U0001F52C Empirical Baseline", "\U0001F52C Baseline Empiris")),
                      tags$span(style = "font-size:11.5px; color:#5c4a72;", i18n_text("83% evictions rent-driven (CGPJ) | 6.5x rent gap (df02)", "83% kasus sewa (CGPJ) | Selisih tarif 6,5x (df02)"))
                    ),
                    tags$div(style = "margin-bottom:8px;",
                      tags$span(class = "badge-projected", i18n_text("\U0001F4C8 Projected Market Sizing", "\U0001F4C8 Proyeksi Pasar")),
                      tags$span(style = "font-size:11.5px; color:#7e5109;", i18n_text("TAM \u20AC200M+ annually | 17,841 displaced families", "TAM \u20AC200M+ per tahun | 17.841 keluarga terdampak"))
                    ),
                    tags$p(i18n_text(
                      "A digital platform connecting displaced residents with long-term property owners willing to offer below-market rents in exchange for guaranteed tenancy & municipal tax credits.",
                      "Platform digital yang menghubungkan penyewa terdampak dengan pemilik properti yang bersedia memberi tarif bersahabat dengan jaminan okupansi stabil & kredit pajak kota."
                    )),
                    tags$span(class = "biz-metric", i18n_text("\U0001F3AF Target: 1-6 month mid-term rentals", "\U0001F3AF Target: Sewa jangka menengah 1-6 bulan")),
                    tags$span(class = "biz-metric", i18n_text("\U0001F4B5 Model: 5-8% platform fee", "\U0001F4B5 Model: Biaya platform 5-8%")),
                    tags$br(), tags$br(),
                    tags$span(class = "biz-score score-high", i18n_text("\u2605 Opportunity Score: HIGH", "\u2605 Skor Peluang: TINGGI"))
                  )
                ),

                tags$div(class = "biz-card",
                  tags$div(class = "biz-card-title", i18n_text("\U0001F4CA 2. Gentrification Risk Analytics (GRA) SaaS", "\U0001F4CA 2. SaaS Analisis Risiko Gentrifikasi (GRA)")),
                  tags$div(class = "biz-card-subtitle", i18n_text("Data Analytics \u2022 B2B \u2022 SaaS", "Analisis Data \u2022 B2B \u2022 SaaS")),
                  tags$div(class = "biz-card-body",
                    tags$div(style = "margin-bottom:6px;",
                      tags$span(class = "badge-empirical", i18n_text("\U0001F52C Empirical Baseline", "\U0001F52C Baseline Empiris")),
                      tags$span(style = "font-size:11.5px; color:#5c4a72;", i18n_text("51 census tracts spatial vulnerability model (df09)", "Model kerentanan spasial 51 census tracts (df09)"))
                    ),
                    tags$div(style = "margin-bottom:8px;",
                      tags$span(class = "badge-projected", i18n_text("\U0001F4C8 Projected Market Sizing", "\U0001F4C8 Proyeksi Pasar")),
                      tags$span(style = "font-size:11.5px; color:#7e5109;", i18n_text("300+ EU tourist cities | \u20AC5K-50K/yr SaaS contracts", "300+ kota wisata Eropa | Kontrak SaaS \u20AC5K-50K/thn"))
                    ),
                    tags$p(i18n_text(
                      "Predictive SaaS for city halls and urban planners offering real-time gentrification risk indices, tourism pressure mapping, and zoning simulation tools.",
                      "SaaS prediktif untuk pemerintah kota dan perencana kota yang menyediakan indeks risiko gentrifikasi real-time, pemetaan tekanan wisata, dan simulasi kebijakan zonasi."
                    )),
                    tags$span(class = "biz-metric", i18n_text("\U0001F4CA Real-time Airbnb & rent monitoring", "\U0001F4CA Monitoring real-time Airbnb & sewa")),
                    tags$span(class = "biz-metric", i18n_text("\U0001F3D9\uFE0F B2G Municipal procurement", "\U0001F3D9\uFE0F Pengadaan B2G Pemerintah Kota")),
                    tags$br(), tags$br(),
                    tags$span(class = "biz-score score-high", i18n_text("\u2605 Opportunity Score: HIGH", "\u2605 Skor Peluang: TINGGI"))
                  )
                )
              ),

              column(6,
                tags$div(class = "biz-card",
                  tags$div(class = "biz-card-title", i18n_text("\U0001F30D 3. Ethical Tourism & Community-Based Experiences", "\U0001F30D 3. Pariwisata Etis & Pengalaman Berbasis Komunitas")),
                  tags$div(class = "biz-card-subtitle", i18n_text("Tourism \u2022 Social Enterprise \u2022 Marketplace", "Pariwisata \u2022 Wirausaha Sosial \u2022 Marketplace")),
                  tags$div(class = "biz-card-body",
                    tags$div(style = "margin-bottom:6px;",
                      tags$span(class = "badge-empirical", i18n_text("\U0001F52C Empirical Baseline", "\U0001F52C Baseline Empiris")),
                      tags$span(style = "font-size:11.5px; color:#5c4a72;", i18n_text("42% Barri G\u00F2tic residents left due to tourism pressure (df07)", "42% warga Barri G\u00F2tic pindah akibat tekanan wisata (df07)"))
                    ),
                    tags$div(style = "margin-bottom:8px;",
                      tags$span(class = "badge-projected", i18n_text("\U0001F4C8 Projected Market Sizing", "\U0001F4C8 Proyeksi Pasar")),
                      tags$span(style = "font-size:11.5px; color:#7e5109;", i18n_text("32M annual tourists in Barcelona | 8-15% commission", "32 juta turis/thn di Barcelona | Komisi 8-15%"))
                    ),
                    tags$p(i18n_text(
                      "Community-vetted booking platform routing tourist spending directly to local resident associations, supporting neighborhood preservation and cultural heritage.",
                      "Platform pemesanan wisata berizin komunitas yang menyalurkan belanja wisatawan langsung ke asosiasi warga lokal guna mendukung pelestarian kampung kota."
                    )),
                    tags$span(class = "biz-metric", i18n_text("\U0001F91D Verified by neighborhood councils", "\U0001F91D Terverifikasi dewan warga lokal")),
                    tags$span(class = "biz-metric", i18n_text("\U0001F338 Re-invests in anti-displacement", "\U0001F338 Investasi balik cegah penggusuran")),
                    tags$br(), tags$br(),
                    tags$span(class = "biz-score score-high", i18n_text("\u2605 Opportunity Score: HIGH", "\u2605 Skor Peluang: TINGGI"))
                  )
                ),

                tags$div(class = "biz-card",
                  tags$div(class = "biz-card-title", i18n_text("\U0001F3E8 4. Smart Hotel Revenue Optimization", "\U0001F3E8 4. Optimasi Pendapatan Hotel Pintar")),
                  tags$div(class = "biz-card-subtitle", i18n_text("HotelTech \u2022 AI \u2022 Revenue Management", "HotelTech \u2022 AI \u2022 Manajemen Pendapatan")),
                  tags$div(class = "biz-card-body",
                    tags$div(style = "margin-bottom:6px;",
                      tags$span(class = "badge-empirical", i18n_text("\U0001F52C Empirical Baseline", "\U0001F52C Baseline Empiris")),
                      tags$span(style = "font-size:11.5px; color:#5c4a72;", i18n_text("ROE gap 2.8% (1-star) vs 8.5% (5-star) in Barcelona (df08)", "Gap ROE 2,8% (bintang 1) vs 8,5% (bintang 5) di Barcelona (df08)"))
                    ),
                    tags$div(style = "margin-bottom:8px;",
                      tags$span(class = "badge-projected", i18n_text("\U0001F4C8 Projected Market Sizing", "\U0001F4C8 Proyeksi Pasar")),
                      tags$span(style = "font-size:11.5px; color:#7e5109;", i18n_text("2,000+ local hotels & guesthouses | \u20AC500-5K/mo SaaS", "2.000+ hotel & penginapan | SaaS \u20AC500-5K/bln"))
                    ),
                    tags$p(i18n_text(
                      "AI dynamic pricing engine assisting traditional independent hotels to competitively counter Airbnb market cannibalization through predictive local demand matching.",
                      "Sistem dynamic pricing AI yang membantu hotel independen tradisional bersaing menghadapi kanibalisasi pasar Airbnb melalui prediksi permintaan wisata lokal."
                    )),
                    tags$span(class = "biz-metric", i18n_text("\U0001F4C8 Targeted ROE uplift: 2-4pp", "\U0001F4C8 Target kenaikan ROE: 2-4 poin")),
                    tags$span(class = "biz-metric", i18n_text("\U0001F916 Automated rate yield optimization", "\U0001F916 Otomasi optimasi yield harga")),
                    tags$br(), tags$br(),
                    tags$span(class = "biz-score score-med", i18n_text("\u2605 Opportunity Score: MEDIUM", "\u2605 Skor Peluang: SEDANG"))
                  )
                )
              )
            )
          )
        ),

        # --- Row 3: Profitability Analysis Chart ---
        fluidRow(
          bs4Card(
            title       = card_title_custom("\U0001F4B0", "Profitability Gap: Airbnb vs Long-Term Rent by City", "Kesenjangan Profitabilitas: Airbnb vs Sewa Jangka Panjang per Kota"),
            width       = 6,
            solidHeader = TRUE,
            collapsible = TRUE,
            shinycssloaders::withSpinner(plotlyOutput("plot_biz_profitability", height = "360px"), type = 4, color = clr_azure)
          ),
          bs4Card(
            title       = card_title_custom("\U0001F3AF", "Seville Tracts: Tourism Profitability vs Unemployment", "Tracts Seville: Profitabilitas Wisata vs Pengangguran"),
            width       = 6,
            solidHeader = TRUE,
            collapsible = TRUE,
            shinycssloaders::withSpinner(plotlyOutput("plot_biz_vulnerability", height = "360px"), type = 4, color = clr_azure)
          )
        ),

        # --- Row 4: Additional Opportunities ---
        fluidRow(
          bs4Card(
            title       = card_title_custom("\U0001F4A1", "Additional Identified Opportunities", "Peluang Bisnis Tambahan Lainnya"),
            width       = 12,
            solidHeader = TRUE,
            collapsible = TRUE,

            fluidRow(
              column(4,
                tags$div(class = "biz-card",
                  tags$div(class = "biz-card-title", i18n_text("\U0001F527 5. Tenant Protection LegalTech", "\U0001F527 5. LegalTech Perlindungan Penyewa")),
                  tags$div(class = "biz-card-body",
                    tags$div(style = "margin-bottom:6px;",
                      tags$span(class = "badge-empirical", i18n_text("\U0001F52C Empirical Baseline", "\U0001F52C Baseline Empiris")),
                      tags$span(style = "font-size:11px; color:#5c4a72;", i18n_text("11,975 cases handled by PAH (df06)", "11.975 kasus ditangani PAH (df06)"))
                    ),
                    tags$div(style = "margin-bottom:8px;",
                      tags$span(class = "badge-projected", i18n_text("\U0001F4C8 Projected Market Sizing", "\U0001F4C8 Proyeksi Pasar")),
                      tags$span(style = "font-size:11px; color:#7e5109;", i18n_text("Freemium + Municipal legal aid subsidies", "Freemium + Subsidi bantuan hukum pemda"))
                    ),
                    tags$p(i18n_text(
                      "AI-assisted legal document generator & rights advisory platform for low-to-middle income tenants facing unfair lease termination.",
                      "Generator dokumen hukum & konsultasi hak hunian berbasis AI bagi penyewa berpenghasilan menengah ke bawah yang terancam pembatalan sewa sepihak."
                    )),
                    tags$span(class = "biz-score score-med", i18n_text("MEDIUM", "SEDANG"))
                  )
                )
              ),
              column(4,
                tags$div(class = "biz-card",
                  tags$div(class = "biz-card-title", i18n_text("\U0001F4F1 6. Neighborhood Quality Monitor App", "\U0001F4F1 6. Aplikasi Pemantau Kualitas Lingkungan")),
                  tags$div(class = "biz-card-body",
                    tags$div(style = "margin-bottom:6px;",
                      tags$span(class = "badge-empirical", i18n_text("\U0001F52C Empirical Baseline", "\U0001F52C Baseline Empiris")),
                      tags$span(style = "font-size:11px; color:#5c4a72;", i18n_text("Drop in neighborhood satisfaction (\u03B2 = -0.31, df01)", "Penurunan kepuasan warga (\u03B2 = -0,31, df01)"))
                    ),
                    tags$div(style = "margin-bottom:8px;",
                      tags$span(class = "badge-projected", i18n_text("\U0001F4C8 Projected Market Sizing", "\U0001F4C8 Proyeksi Pasar")),
                      tags$span(style = "font-size:11px; color:#7e5109;", i18n_text("CivicTech contracts with 50+ European cities", "Kontrak CivicTech di 50+ kota Eropa"))
                    ),
                    tags$p(i18n_text(
                      "Civic reporting tool allowing local residents to document noise, illegal tourist apartments, and public space erosion for smart city data dashboards.",
                      "Aplikasi urun daya pelaporan warga untuk mendokumentasikan kebisingan, apartemen wisata ilegal, dan penurunan fasilitas publik terintegrasi ke dashboard kota."
                    )),
                    tags$span(class = "biz-score score-med", i18n_text("MEDIUM", "SEDANG"))
                  )
                )
              ),
              column(4,
                tags$div(class = "biz-card",
                  tags$div(class = "biz-card-title", i18n_text("\U0001F4DA 7. Policy Compliance RegTech", "\U0001F4DA 7. RegTech Kepatuhan Regulasi Zonasi")),
                  tags$div(class = "biz-card-body",
                    tags$div(style = "margin-bottom:6px;",
                      tags$span(class = "badge-empirical", i18n_text("\U0001F52C Empirical Baseline", "\U0001F52C Baseline Empiris")),
                      tags$span(style = "font-size:11px; color:#5c4a72;", i18n_text("9,600+ unlicensed listings sanctioned under PEUAT (df07)", "9.600+ listing ilegal ditertibkan PEUAT (df07)"))
                    ),
                    tags$div(style = "margin-bottom:8px;",
                      tags$span(class = "badge-projected", i18n_text("\U0001F4C8 Projected Market Sizing", "\U0001F4C8 Proyeksi Pasar")),
                      tags$span(style = "font-size:11px; color:#7e5109;", i18n_text("Host subscription @ \u20AC15-49/property/mo", "Langganan pengelola sewa @ \u20AC15-49/unit/bln"))
                    ),
                    tags$p(i18n_text(
                      "Automated compliance tracking software helping responsible STR operators manage municipal permits, tourism tax remittances, and zoning limits.",
                      "Perangkat lunak kepatuhan otomatis yang membantu pemilik sewa wisata legal mengelola izin operasional, penyetoran pajak wisata, dan batas zonasi."
                    )),
                    tags$span(class = "biz-score score-low", i18n_text("EMERGING", "BERKEMBANG"))
                  )
                )
              )
            )
          )
        )
      )

    )
  ),

  footer = bs4DashFooter(
    left  = tags$span(style = "font-size:12px; color:#8b7fa8;",
      i18n_text(
        "\U0001F338 GentriDash Barcelona | Synthesis of 10 Academic Journals (2015\u20132023)",
        "\U0001F338 GentriDash Barcelona | Sintesis 10 Jurnal Akademis (2015\u20132023)"
      )
    ),
    right = tags$span(style = "font-size:12px; color:#9b8ec4; font-weight:600;",
      i18n_text(
        "\u273F Built with R Shiny \u00B7 bs4Dash \u00B7 Plotly",
        "\u273F Dibangun dengan R Shiny \u00B7 bs4Dash \u00B7 Plotly"
      )
    )
  )
)

# =============================================================================
# SERVER
# =============================================================================
server <- function(input, output, session) {

  # Helper for DT::datatable Indonesian localization
  dt_lang_opt <- function(is_id) {
    if (!is_id) return(NULL)
    list(
      lengthMenu   = "Tampilkan _MENU_ entri",
      search       = "Cari:",
      info         = "Menampilkan _START_ hingga _END_ dari _TOTAL_ entri",
      infoEmpty    = "Menampilkan 0 hingga 0 dari 0 entri",
      infoFiltered = "(disaring dari _MAX_ total entri)",
      zeroRecords  = "Tidak ditemukan data yang sesuai",
      emptyTable   = "Tidak ada data tersedia di tabel",
      paginate     = list(
        first    = "Pertama",
        last     = "Terakhir",
        `next`   = "Berikutnya",
        previous = "Sebelumnya"
      )
    )
  }

  # ---------------------------------------------------------------------------
  # DYNAMIC BILINGUAL SLIDERS & BUTTONS (renderUI)
  # Prevents updateSliderInput crashes and ensures instant prefix/postfix i18n
  # ---------------------------------------------------------------------------

  output$slider_hari_occ_ui <- renderUI({
    lang <- req(input$selected_lang)
    val <- isolate(input$slider_hari_occ)
    if (is.null(val)) val <- 10
    is_id <- identical(lang, "id")
    sliderInput(
      "slider_hari_occ",
      label = if (is_id) "\U0001F5D3\uFE0F Hari Okupansi Airbnb per Bulan" else "\U0001F5D3\uFE0F Airbnb Occupancy Days per Month",
      min = 1, max = 30, value = val, step = 1,
      post = if (is_id) " hari" else " days"
    )
  })

  output$slider_listing_ui <- renderUI({
    lang <- req(input$selected_lang)
    val <- isolate(input$slider_listing)
    if (is.null(val)) val <- 54
    is_id <- identical(lang, "id")
    sliderInput(
      "slider_listing",
      label = if (is_id) "\U0001F3D8\uFE0F Slider 2 \u2014 Tambahan Listing Airbnb per Wilayah/BSA" else "\U0001F3D8\uFE0F Slider 2 \u2014 Additional Airbnb Listings per Neighborhood/BSA",
      min = 0, max = 250, value = val, step = 5,
      post = if (is_id) " listing" else " listings"
    )
  })

  output$slider_sewa_awal_ui <- renderUI({
    lang <- req(input$selected_lang)
    val <- isolate(input$slider_sewa_awal)
    if (is.null(val)) val <- 796
    is_id <- identical(lang, "id")
    sliderInput(
      "slider_sewa_awal",
      label = if (is_id) "\U0001F4B6 Slider 3 \u2014 Sewa Awal Penduduk" else "\U0001F4B6 Slider 3 \u2014 Initial Resident Rent",
      min = 400, max = 1500, value = val, step = 10,
      pre = "\u20AC ", post = if (is_id) "/bln" else "/mo"
    )
  })

  output$slider_tahun_gusuran_ui <- renderUI({
    lang <- req(input$selected_lang)
    val <- isolate(input$slider_tahun_gusuran)
    if (is.null(val)) val <- c(2013, 2018)
    is_id <- identical(lang, "id")
    sliderInput(
      "slider_tahun_gusuran",
      label = if (is_id) "\U0001F4C5 Rentang Tahun Penggusuran:" else "\U0001F4C5 Eviction Year Range:",
      min = 2013, max = 2018,
      value = val,
      step = 1, sep = "", ticks = TRUE
    )
  })

  output$slider_profit_ui <- renderUI({
    lang <- req(input$selected_lang)
    val <- isolate(input$slider_profit)
    if (is.null(val)) val <- 0
    is_id <- identical(lang, "id")
    sliderInput(
      "slider_profit",
      label = if (is_id) "\U0001F4B0 Slider 5 \u2014 Min. Profitabilitas Sewa Wisata (%)" else "\U0001F4B0 Slider 5 \u2014 Min. Tourism Rental Profitability (%)",
      min = 0, max = 200, value = val, step = 5,
      post = "%"
    )
  })

  output$slider_pengangguran_ui <- renderUI({
    lang <- req(input$selected_lang)
    val <- isolate(input$slider_pengangguran)
    if (is.null(val)) val <- 50
    is_id <- identical(lang, "id")
    sliderInput(
      "slider_pengangguran",
      label = if (is_id) "\U0001F4C9 Slider 6 \u2014 Maks. Tingkat Pengangguran (%)" else "\U0001F4C9 Slider 6 \u2014 Max. Unemployment Rate (%)",
      min = 5, max = 50, value = val, step = 1,
      post = "%"
    )
  })

  output$slider_kepadatan_ui <- renderUI({
    lang <- req(input$selected_lang)
    val <- isolate(input$slider_kepadatan)
    if (is.null(val)) val <- 0
    is_id <- identical(lang, "id")
    sliderInput(
      "slider_kepadatan",
      label = if (is_id) "\U0001F3E8 Slider 7 \u2014 Min. Kepadatan Hunian Wisata (%)" else "\U0001F3E8 Slider 7 \u2014 Min. Tourism Housing Density (%)",
      min = 0, max = 1.8, value = val, step = 0.05,
      post = "%"
    )
  })

  output$slider_baris_ui <- renderUI({
    lang <- req(input$selected_lang)
    val <- isolate(input$slider_baris)
    if (is.null(val)) val <- 20
    is_id <- identical(lang, "id")
    sliderInput(
      "slider_baris",
      label = if (is_id) "\U0001F4CF Slider 8 \u2014 Baris Ditampilkan" else "\U0001F4CF Slider 8 \u2014 Rows Displayed",
      min = 5, max = 100, value = val, step = 5,
      post = if (is_id) " baris" else " rows"
    )
  })

  output$btn_download_ui <- renderUI({
    lang <- req(input$selected_lang)
    is_id <- identical(lang, "id")
    downloadButton("btn_download", if (is_id) "\u2B07 Unduh CSV" else "\u2B07 Download CSV", class = "btn-download", icon = NULL)
  })

  output$btn_download_report_ui <- renderUI({
    lang <- req(input$selected_lang)
    is_id <- identical(lang, "id")
    downloadButton("btn_download_report", if (is_id) "\U0001F4C4 Laporan Ringkas" else "\U0001F4C4 Summary Report", class = "btn-download-report", icon = NULL)
  })

  # ---------------------------------------------------------------------------
  # LANGUAGE SWITCHER OBSERVER (English default, Indonesian option)
  # ---------------------------------------------------------------------------
  observeEvent(input$selected_lang, {
    lang <- input$selected_lang
    if (identical(lang, "id")) {
      updateSelectInput(session, "sel_variabel_panel", label = "\U0001F4CA Pilih Variabel:",
        choices = c(
          "Harga Sewa Bulanan (EUR)"                = "harga_sewa_bulanan_eur",
          "Listing Airbnb per 1.000 Hunian"        = "listing_airbnb_per_1000_hunian",
          "Harga Rumah per m\u00B2 (EUR)"               = "harga_rumah_per_m2_eur",
          "Kepuasan Lingkungan (Skala 1-10)"       = "kepuasan_lingkungan_skala_1_10",
          "Pendatang Baru per 1.000 Penduduk"      = "pendatang_baru_per_1000_penduduk",
          "Perpindahan Internal per 1.000 Pend."   = "perpindahan_internal_per_1000_penduduk"
        ),
        selected = input$sel_variabel_panel
      )
      updateSelectInput(session, "reg_dataset", label = "\U0001F4C1 Pilih Dataset:",
        choices = c(
          "Census Tracts Seville (df09)" = "df09",
          "Panel Amsterdam vs Barcelona (df01)" = "df01"
        ),
        selected = input$reg_dataset
      )
      updateSelectInput(session, "sel_csv_explore", label = "\U0001F4C2 Pilih Berkas CSV:",
        choices = all_csv_files_id,
        selected = input$sel_csv_explore
      )
    } else {
      updateSelectInput(session, "sel_variabel_panel", label = "\U0001F4CA Select Variable:",
        choices = c(
          "Monthly Rent (EUR)"                  = "harga_sewa_bulanan_eur",
          "Airbnb Listings per 1,000 Housing"   = "listing_airbnb_per_1000_hunian",
          "House Price per m\u00B2 (EUR)"            = "harga_rumah_per_m2_eur",
          "Neighborhood Satisfaction (1-10)"    = "kepuasan_lingkungan_skala_1_10",
          "New Arrivals per 1,000 Residents"    = "pendatang_baru_per_1000_penduduk",
          "Internal Migration per 1,000 Res."   = "perpindahan_internal_per_1000_penduduk"
        ),
        selected = input$sel_variabel_panel
      )
      updateSelectInput(session, "reg_dataset", label = "\U0001F4C1 Select Dataset:",
        choices = c(
          "Seville Census Tracts (df09)" = "df09",
          "Amsterdam vs Barcelona Panel (df01)" = "df01"
        ),
        selected = input$reg_dataset
      )
      updateSelectInput(session, "sel_csv_explore", label = "\U0001F4C2 Select CSV File:",
        choices = all_csv_files,
        selected = input$sel_csv_explore
      )
    }
  }, ignoreInit = TRUE)

  # ---------------------------------------------------------------------------
  # HOME / BERANDA TAB NAVIGATION OBSERVERS
  # ---------------------------------------------------------------------------
  observeEvent(input$btn_start_explore, {
    updateTabItems(session, "sidebar_menu", "tab_overview")
  })
  observeEvent(input$btn_start_explore_bottom, {
    updateTabItems(session, "sidebar_menu", "tab_overview")
  })
  observeEvent(input$btn_nav_overview, {
    updateTabItems(session, "sidebar_menu", "tab_overview")
  })
  observeEvent(input$btn_nav_ekon, {
    updateTabItems(session, "sidebar_menu", "tab_ekon")
  })
  observeEvent(input$btn_nav_penggusuran, {
    updateTabItems(session, "sidebar_menu", "tab_penggusuran")
  })
  observeEvent(input$btn_nav_kerentanan, {
    updateTabItems(session, "sidebar_menu", "tab_kerentanan")
  })
  observeEvent(input$btn_nav_eksplorasi, {
    updateTabItems(session, "sidebar_menu", "tab_eksplorasi")
  })
  observeEvent(input$btn_nav_regression, {
    updateTabItems(session, "sidebar_menu", "tab_regression")
  })
  observeEvent(input$btn_nav_business, {
    updateTabItems(session, "sidebar_menu", "tab_business")
  })
  observeEvent(input$lnk_issue_str, {
    updateTabItems(session, "sidebar_menu", "tab_kerentanan")
  })
  observeEvent(input$lnk_issue_rent, {
    updateTabItems(session, "sidebar_menu", "tab_ekon")
  })
  observeEvent(input$lnk_issue_evict, {
    updateTabItems(session, "sidebar_menu", "tab_penggusuran")
  })
  observeEvent(input$lnk_issue_causal, {
    updateTabItems(session, "sidebar_menu", "tab_regression")
  })

  # ---------------------------------------------------------------------------
  # TAB 1: AIRBNB REVENUE — SLIDER 1
  # ---------------------------------------------------------------------------

  df_pendapatan_react <- reactive({
    hari <- if (is.null(input$slider_hari_occ)) 10 else input$slider_hari_occ
    df02 %>%
      mutate(
        pendapatan_airbnb = tarif_airbnb_per_hari_eur * hari,
        sewa_jk_panjang   = sewa_jangka_panjang_per_hari_eur * 30,
        rasio             = round(pendapatan_airbnb / sewa_jk_panjang, 2)
      )
  })

  output$plot_pendapatan_kota <- renderPlotly({
    df <- df_pendapatan_react()
    is_id <- identical(input$selected_lang, "id")
    hari <- if (is.null(input$slider_hari_occ)) 10 else input$slider_hari_occ
    max_y <- max(c(df$pendapatan_airbnb, df$sewa_jk_panjang), na.rm = TRUE)

    fig <- plot_ly(df, x = ~kota, type = "bar",
      name = if (is_id) paste0("Pendapatan Airbnb (", hari, " hari/bln)") else paste0("Airbnb Revenue (", hari, " days/mo)"),
      y    = ~pendapatan_airbnb,
      marker = list(color = clr_coral, opacity = 0.9),
      text  = ~paste0("\u20AC", format(round(pendapatan_airbnb), big.mark = ",")),
      textposition = "outside",
      hovertemplate = if (is_id) paste0(
        "<b>%{x}</b><br>",
        "Pendapatan Airbnb: \u20AC%{y:,.0f}/bln<extra></extra>"
      ) else paste0(
        "<b>%{x}</b><br>",
        "Airbnb Revenue: \u20AC%{y:,.0f}/mo<extra></extra>"
      )
    ) %>%
      add_trace(
        name = if (is_id) "Sewa Jangka Panjang (\u20AC/bln)" else "Long-Term Rent (\u20AC/mo)",
        y    = ~sewa_jk_panjang,
        marker = list(color = clr_teal, opacity = 0.85),
        text  = ~paste0("\u20AC", format(round(sewa_jk_panjang), big.mark = ",")),
        textposition = "outside",
        hovertemplate = if (is_id) paste0(
          "<b>%{x}</b><br>",
          "Sewa Lokal: \u20AC%{y:,.0f}/bln<extra></extra>"
        ) else paste0(
          "<b>%{x}</b><br>",
          "Local Rent: \u20AC%{y:,.0f}/mo<extra></extra>"
        )
      ) %>%
      layout(
        barmode   = "group",
        title     = list(
          text = if (is_id) paste0("Pendapatan Airbnb (", hari, " hari/bln) vs Sewa Lokal per Kota") else paste0("Airbnb Revenue (", hari, " days/mo) vs Local Rent by City"),
          font = list(size = 14, color = clr_navy)
        ),
        xaxis     = list(title = if (is_id) "Kota" else "City", tickfont = list(size = 12)),
        yaxis     = list(title = if (is_id) "EUR / Bulan" else "EUR / Month", tickprefix = "\u20AC", rangemode = "tozero", range = c(0, max_y * 1.18)),
        legend    = list(orientation = "h", y = -0.22, x = 0.5, xanchor = "center"),
        plot_bgcolor  = "rgba(0,0,0,0)",
        paper_bgcolor = "rgba(0,0,0,0)",
        font      = list(family = "Segoe UI, Arial"),
        margin    = list(t = 50, b = 65)
      )
    fig %>% config(responsive = TRUE, displaylogo = FALSE, displayModeBar = FALSE)
  })

  output$interp_pendapatan <- renderUI({
    df  <- df_pendapatan_react()
    bcn <- df[df$kota == "Barcelona", ]
    ny  <- df[df$kota == "New York", ]
    is_id <- identical(input$selected_lang, "id")
    if (is_id) {
      tags$div(
        tags$p(
          tags$b("Barcelona: "), sprintf("\u20AC%d Airbnb vs \u20AC%d sewa lokal \u2014 rasio %.1fx",
            round(bcn$pendapatan_airbnb), round(bcn$sewa_jk_panjang), bcn$rasio)
        ),
        tags$p(
          tags$b("New York: "), sprintf("\u20AC%d Airbnb vs \u20AC%d sewa lokal \u2014 rasio %.1fx",
            round(ny$pendapatan_airbnb), round(ny$sewa_jk_panjang), ny$rasio)
        ),
        tags$p(style = "color: #f43f5e; font-size:12px; font-weight:600;",
          if (bcn$rasio > 2)
            "\u26A0\uFE0F Airbnb jauh lebih menguntungkan \u2192 tekanan kuat mengonversi hunian ke sewa wisata."
          else if (bcn$rasio > 1)
            "\U0001F4CA Airbnb masih lebih menguntungkan \u2192 insentif bagi pemilik beralih ke sewa wisata."
          else
            "\u2705 Pada tingkat okupansi ini, sewa jangka panjang lebih kompetitif."
        )
      )
    } else {
      tags$div(
        tags$p(
          tags$b("Barcelona: "), sprintf("\u20AC%d Airbnb vs \u20AC%d local rent \u2014 ratio %.1fx",
            round(bcn$pendapatan_airbnb), round(bcn$sewa_jk_panjang), bcn$rasio)
        ),
        tags$p(
          tags$b("New York: "), sprintf("\u20AC%d Airbnb vs \u20AC%d local rent \u2014 ratio %.1fx",
            round(ny$pendapatan_airbnb), round(ny$sewa_jk_panjang), ny$rasio)
        ),
        tags$p(style = "color: #f43f5e; font-size:12px; font-weight:600;",
          if (bcn$rasio > 2)
            "\u26A0\uFE0F Airbnb is far more profitable \u2192 high pressure to convert housing to STR."
          else if (bcn$rasio > 1)
            "\U0001F4CA Airbnb is still more profitable \u2192 incentive for owners to switch to STR."
          else
            "\u2705 At this occupancy, long-term rent is more competitive."
        )
      )
    }
  })

  # --- Plot Panel Amsterdam vs Barcelona ---
  output$plot_panel_amst_bcn <- renderPlotly({
    var   <- req(input$sel_variabel_panel)
    is_id <- identical(input$selected_lang, "id")
    label_map_en <- c(
      harga_sewa_bulanan_eur                 = "Monthly Rent (\u20AC)",
      listing_airbnb_per_1000_hunian         = "Airbnb Listings per 1,000 Housing",
      harga_rumah_per_m2_eur                 = "House Price per m\u00B2 (\u20AC)",
      kepuasan_lingkungan_skala_1_10         = "Neighborhood Satisfaction (1\u201310)",
      pendatang_baru_per_1000_penduduk       = "New Arrivals per 1,000 Residents",
      perpindahan_internal_per_1000_penduduk = "Internal Migration per 1,000 Residents"
    )
    label_map_id <- c(
      harga_sewa_bulanan_eur                 = "Harga Sewa Bulanan (\u20AC)",
      listing_airbnb_per_1000_hunian         = "Listing Airbnb per 1.000 Hunian",
      harga_rumah_per_m2_eur                 = "Harga Rumah per m\u00B2 (\u20AC)",
      kepuasan_lingkungan_skala_1_10         = "Kepuasan Lingkungan (1\u201310)",
      pendatang_baru_per_1000_penduduk       = "Pendatang Baru per 1.000 Penduduk",
      perpindahan_internal_per_1000_penduduk = "Perpindahan Internal per 1.000 Penduduk"
    )
    label_map <- if (is_id) label_map_id else label_map_en
    var_label <- if (var %in% names(label_map)) label_map[[var]] else var

    y_title <- if (nchar(var_label) > 14 && grepl(" ", var_label)) {
      words <- strsplit(var_label, " ")[[1]]
      mid <- ceiling(length(words) / 2)
      paste0(paste(words[1:mid], collapse = " "), "<br>", paste(words[(mid + 1):length(words)], collapse = " "))
    } else {
      var_label
    }

    x_levels <- c("Amsterdam<br>(2017)", "Amsterdam<br>(2019)",
                  "Barcelona<br>(2017)", "Barcelona<br>(2019)")

    df_panel <- df01 %>%
      filter(variabel == var) %>%
      mutate(
        kota_tahun = factor(paste0(kota, "<br>(", tahun, ")"), levels = x_levels),
        label_val  = paste0(mean, " (n=", n_observasi, ")")
      )

    fig <- plot_ly(
      df_panel,
      x     = ~kota_tahun,
      y     = ~mean,
      color = ~kota,
      colors = c("Amsterdam" = clr_teal, "Barcelona" = clr_coral),
      type  = "bar",
      error_y = list(type = "data", array = ~sd, visible = TRUE, color = "#555"),
      text = ~if (is_id) paste0(
        "<b>", kota, " (", tahun, ")</b><br>",
        "Rata-rata: ", round(mean, 2), "<br>",
        "Min: ", min, " | Maks: ", max, "<br>",
        "n = ", n_observasi
      ) else paste0(
        "<b>", kota, " (", tahun, ")</b><br>",
        "Mean: ", round(mean, 2), "<br>",
        "Min: ", min, " | Max: ", max, "<br>",
        "n = ", n_observasi
      ),
      hovertemplate = "%{text}<extra></extra>"
    ) %>%
      layout(
        barmode = "group",
        title   = list(
          text = if (is_id) paste0("Perbandingan Panel Amsterdam vs Barcelona:<br>", var_label) else paste0("Amsterdam vs Barcelona Panel:<br>", var_label),
          x = 0.5, xanchor = "center", y = 0.96, yanchor = "top",
          font = list(size = 13, color = clr_navy)
        ),
        xaxis   = list(
          title = list(text = if (is_id) "Kota \u2013 Tahun" else "City \u2013 Year", standoff = 10),
          tickangle = 0,
          tickfont = list(size = 10.5)
        ),
        yaxis   = list(
          title = list(text = y_title, font = list(size = 12))
        ),
        legend  = list(orientation = "h", x = 0.5, xanchor = "center", y = 1.02, yanchor = "bottom"),
        plot_bgcolor  = "rgba(0,0,0,0)",
        paper_bgcolor = "rgba(0,0,0,0)",
        font    = list(family = "Segoe UI, Arial"),
        margin  = list(t = 85, b = 75, l = 70, r = 25)
      )
    fig %>% config(responsive = TRUE, displaylogo = FALSE, displayModeBar = FALSE)
  })

  # ---------------------------------------------------------------------------
  # TAB 2: ECONOMETRIC SIMULATOR — SLIDER 2 & 3
  # ---------------------------------------------------------------------------

  ekon_react <- reactive({
    n_listing   <- if (is.null(input$slider_listing)) 54 else input$slider_listing
    sewa_awal   <- if (is.null(input$slider_sewa_awal)) 796 else input$slider_sewa_awal
    faktor      <- n_listing / 100

    # Theoretical linear calculation from Garcia-Lopez et al. (2020)
    raw_delta_rt <- round(-2.4 * faktor, 2)
    # Physical boundary: resident households decline cannot drop past -100%
    delta_rt     <- max(raw_delta_rt, -100.0)

    list(
      n_listing     = n_listing,
      sewa_awal     = sewa_awal,
      delta_sewa    = round(3.5  * faktor, 2),
      delta_trans   = round(8.5  * faktor, 2),
      delta_iklan   = round(6.8  * faktor, 2),
      delta_rt      = delta_rt,
      raw_delta_rt  = raw_delta_rt,
      is_capped     = raw_delta_rt < -100.0,
      sewa_baru     = round(sewa_awal * (1 + 3.5 * faktor / 100), 0),
      sewa_tambahan = round(sewa_awal * 3.5 * faktor / 100, 0)
    )
  })

  output$ekon_dynamic_insight <- renderUI({
    e <- ekon_react()
    is_id <- identical(input$selected_lang, "id")
    base_listings <- 54
    base_sewa_pct <- round(3.5 * base_listings / 100, 2)   # +1.89%
    diff_sewa_pp  <- round(e$delta_sewa - base_sewa_pct, 2)
    diff_list     <- e$n_listing - base_listings

    sev_color <- if (e$n_listing == 0) {
      "#15483e"
    } else if (e$n_listing <= 60) {
      "#0f766e"
    } else if (e$n_listing <= 150) {
      "#b45309"
    } else {
      "#be123c"
    }

    sev_badge <- if (is_id) {
      if (e$n_listing == 0) "Tekanan Nol" else if (e$n_listing <= 60) "Baseline Moderat" else if (e$n_listing <= 150) "Tekanan Tinggi" else "Risiko Gentrifikasi Kritis"
    } else {
      if (e$n_listing == 0) "Zero Pressure" else if (e$n_listing <= 60) "Moderate Baseline" else if (e$n_listing <= 150) "High Pressure" else "Critical Displacement Risk"
    }

    pp_str <- paste0(ifelse(diff_sewa_pp >= 0, "+", ""), sprintf("%.2f", diff_sewa_pp), " pp")
    list_str <- paste0(ifelse(diff_list >= 0, "+", ""), diff_list)

    if (is_id) {
      tags$div(
        class = "ekon-insight-box",
        tags$div(
          style = "display: flex; justify-content: space-between; align-items: center; flex-wrap: wrap; gap: 6px; margin-bottom: 6px;",
          tags$span(style = "font-weight: 700; font-size: 13px; color: #5c4a72;", "\U0001F50D Dynamic Insight — Dampak Skenario Pasar Hunian"),
          tags$span(style = paste0("font-size: 11px; font-weight: 700; padding: 2px 10px; border-radius: 12px; background: rgba(255,255,255,0.85); color: ", sev_color, "; border: 1px solid ", sev_color, ";"), sev_badge)
        ),
        tags$p(
          style = "font-size: 12.2px; color: #3d3450; margin-bottom: 0; line-height: 1.55;",
          sprintf(
            "Pada skenario %d listing (%s dibanding baseline 54 listing/BSA), tekanan kenaikan sewa berubah sebesar %s dari baseline (+1,89%%), mendorong sewa lokal dari \u20AC%s menjadi \u20AC%s/bln (+\u20AC%s). Arah dampak: harga transaksi properti naik +%.2f%% sementara populasi rumah tangga warga menyusut %.2f%%.",
            e$n_listing, list_str, pp_str,
            format(e$sewa_awal, big.mark = ","), format(e$sewa_baru, big.mark = ","), format(e$sewa_tambahan, big.mark = ","),
            e$delta_trans, e$delta_rt
          )
        )
      )
    } else {
      tags$div(
        class = "ekon-insight-box",
        tags$div(
          style = "display: flex; justify-content: space-between; align-items: center; flex-wrap: wrap; gap: 6px; margin-bottom: 6px;",
          tags$span(style = "font-weight: 700; font-size: 13px; color: #5c4a72;", "\U0001F50D Dynamic Insight — Housing Market Scenario Summary"),
          tags$span(style = paste0("font-size: 11px; font-weight: 700; padding: 2px 10px; border-radius: 12px; background: rgba(255,255,255,0.85); color: ", sev_color, "; border: 1px solid ", sev_color, ";"), sev_badge)
        ),
        tags$p(
          style = "font-size: 12.2px; color: #3d3450; margin-bottom: 0; line-height: 1.55;",
          sprintf(
            "At %d listings (%s vs. the 54 listings/BSA baseline), rent inflation shifts by %s relative to baseline (+1.89%%), pushing monthly resident rent from \u20AC%s to \u20AC%s/mo (+\u20AC%s). Market direction: transaction prices surge +%.2f%% while resident households contract by %.2f%%.",
            e$n_listing, list_str, pp_str,
            format(e$sewa_awal, big.mark = ","), format(e$sewa_baru, big.mark = ","), format(e$sewa_tambahan, big.mark = ","),
            e$delta_trans, e$delta_rt
          )
        )
      )
    }
  })

  output$interp_ekon <- renderUI({
    e <- ekon_react()
    is_id <- identical(input$selected_lang, "id")
    if (is_id) {
      tags$div(
        tags$p(
          tags$b("\U0001F4CC Parameter Input: "), e$n_listing, " listing | \u20AC", e$sewa_awal, "/bln"
        ),
        tags$p(
          tags$b(style = "color:#f43f5e; font-weight:700;", "Kenaikan Sewa: "), sprintf("+%.1f%%", e$delta_sewa),
          " \u2192 Proyeksi sewa baru: \u20AC", format(e$sewa_baru, big.mark = ","),
          " (+\u20AC", e$sewa_tambahan, "/bln)"
        ),
        tags$p(tags$b("Kenaikan Harga Transaksi: "), sprintf("+%.1f%%", e$delta_trans)),
        tags$p(tags$b("Kenaikan Harga Iklan: "), sprintf("+%.1f%%", e$delta_iklan)),
        tags$p(
          tags$b(style = "color:#f43f5e; font-weight:700;", "Perubahan Rumah Tangga Warga: "), sprintf("%.1f%%", e$delta_rt),
          if (e$is_capped) " (dibatasi batas fisik -100%)" else " (penduduk lokal tersingkir)"
        ),
        tags$p(style = "font-size:11.5px; color:#7b68a0; margin-top:8px; border-top:1px dashed #e8dff5; padding-top:6px;",
          "\u26A0\uFE0F Batas Model Linier: Berdasarkan elastisitas marjinal Garcia-Lopez et al. (2020). Model linier mengasumsikan efek konstan; dalam kenyataannya terdapat ambang batas saturasi pasar dan penurunan rumah tangga dibatasi maksimal -100%."
        )
      )
    } else {
      tags$div(
        tags$p(
          tags$b("\U0001F4CC Input Parameters: "), e$n_listing, " listings | \u20AC", e$sewa_awal, "/mo"
        ),
        tags$p(
          tags$b(style = "color:#f43f5e; font-weight:700;", "Rent Increase: "), sprintf("+%.1f%%", e$delta_sewa),
          " \u2192 New projected rent: \u20AC", format(e$sewa_baru, big.mark = ","),
          " (+\u20AC", e$sewa_tambahan, "/mo)"
        ),
        tags$p(tags$b("Transaction Price Increase: "), sprintf("+%.1f%%", e$delta_trans)),
        tags$p(tags$b("Listing Price Increase: "), sprintf("+%.1f%%", e$delta_iklan)),
        tags$p(
          tags$b(style = "color:#f43f5e; font-weight:700;", "Resident Households Change: "), sprintf("%.1f%%", e$delta_rt),
          if (e$is_capped) " (capped at physical -100% boundary)" else " (local resident displacement)"
        ),
        tags$p(style = "font-size:11.5px; color:#7b68a0; margin-top:8px; border-top:1px dashed #e8dff5; padding-top:6px;",
          "\u26A0\uFE0F Linear Model Boundary: Derived from empirical marginal elasticities in Garcia-Lopez et al. (2020). Linear extrapolation assumes constant marginal effects; urban markets exhibit saturation thresholds and household loss is physically capped at -100%."
        )
      )
    }
  })

  output$plot_dampak_ekon <- renderPlotly({
    e     <- ekon_react()
    is_id <- identical(input$selected_lang, "id")
    cats_en <- c("Rent Price Increase", "Transaction Price Increase",
                 "Listing Price Increase", "Resident Household Decline")
    cats_id <- c("Kenaikan Harga Sewa", "Kenaikan Harga Transaksi",
                 "Kenaikan Harga Penawaran", "Penurunan Rumah Tangga")
    cats <- if (is_id) cats_id else cats_en
    vals <- c(e$delta_sewa, e$delta_trans, e$delta_iklan, e$delta_rt)
    cols <- c(clr_rose, clr_gold, clr_emerald, clr_indigo)

    df_ekon_sim <- data.frame(
      indicator = factor(cats, levels = cats),
      value     = vals,
      color     = cols
    )

    y_min <- min(c(0, vals), na.rm = TRUE)
    y_max <- max(c(0, vals), na.rm = TRUE)
    pad   <- max(abs(c(y_min, y_max))) * 0.22
    if (pad == 0) pad <- 5

    fig <- plot_ly(df_ekon_sim,
      x    = ~indicator,
      y    = ~value,
      type = "bar",
      marker = list(color = cols, opacity = 0.9),
      text = ~paste0(ifelse(value > 0, "+", ""), round(value, 1), "%"),
      textposition = "outside",
      hovertemplate = if (is_id) "<b>%{x}</b><br>Perubahan: %{y:.2f}%<extra></extra>" else "<b>%{x}</b><br>Change: %{y:.2f}%<extra></extra>"
    ) %>%
      layout(
        title  = list(
          text = if (is_id) paste0("Proyeksi Dampak: ", e$n_listing, " Tambahan Listing Airbnb") else paste0("Impact Projection: ", e$n_listing, " Additional Airbnb Listings"),
          font = list(size = 13, color = clr_navy)
        ),
        xaxis  = list(title = "", tickfont = list(size = 11)),
        yaxis  = list(title = if (is_id) "Perubahan (%)" else "Change (%)", ticksuffix = "%", range = c(y_min - pad, y_max + pad)),
        shapes = list(list(type="line", x0=-0.5, x1=3.5, y0=0, y1=0,
                           line = list(color="#999", width=1, dash="dot"))),
        plot_bgcolor  = "rgba(0,0,0,0)",
        paper_bgcolor = "rgba(0,0,0,0)",
        font   = list(family = "Segoe UI, Arial"),
        margin = list(t = 45, b = 20)
      )
    fig %>% config(responsive = TRUE, displaylogo = FALSE, displayModeBar = FALSE)
  })

  output$plot_bsa_compare <- renderPlotly({
    is_id <- identical(input$selected_lang, "id")
    df_bsa <- df03 %>%
      select(kelompok_wilayah, tahun, rata_rata_listing_airbnb, harga_sewa_eur_per_m2,
             harga_penawaran_jual_eur_per_m2, tingkat_pengangguran_persen) %>%
      mutate(
        kelompok_label = if (is_id) {
          ifelse(kelompok_wilayah == "All_BSAs", "Seluruh BSA", "Wilayah Airbnb Tinggi (Desil Teratas)")
        } else {
          ifelse(kelompok_wilayah == "All_BSAs", "All BSAs", "High Airbnb Areas (Top Decile)")
        },
        x_short = if (is_id) {
          ifelse(kelompok_wilayah == "All_BSAs", "Seluruh<br>BSA", "Wilayah<br>Airbnb Tinggi")
        } else {
          ifelse(kelompok_wilayah == "All_BSAs", "All<br>BSAs", "High-Airbnb<br>Areas")
        },
        label = paste0(x_short, "<br>(", tahun, ")")
      )

    lvl_order <- if (is_id) {
      c("Seluruh<br>BSA<br>(2012)", "Seluruh<br>BSA<br>(2016)",
        "Wilayah<br>Airbnb Tinggi<br>(2012)", "Wilayah<br>Airbnb Tinggi<br>(2016)")
    } else {
      c("All<br>BSAs<br>(2012)", "All<br>BSAs<br>(2016)",
        "High-Airbnb<br>Areas<br>(2012)", "High-Airbnb<br>Areas<br>(2016)")
    }
    df_bsa$label <- factor(df_bsa$label, levels = lvl_order)

    c_map <- if (is_id) {
      c("Seluruh BSA" = clr_teal, "Wilayah Airbnb Tinggi (Desil Teratas)" = clr_coral)
    } else {
      c("All BSAs" = clr_teal, "High Airbnb Areas (Top Decile)" = clr_coral)
    }

    fig <- plot_ly(df_bsa,
      x    = ~label,
      y    = ~harga_sewa_eur_per_m2,
      type = "scatter", mode = "lines+markers",
      color = ~kelompok_label,
      colors = c_map,
      size   = ~rata_rata_listing_airbnb,
      sizes  = c(10, 40),
      line   = list(width = 2.5),
      marker = list(opacity = 0.85),
      text = ~if (is_id) paste0(
        "<b>", kelompok_label, " (", tahun, ")</b><br>",
        "Sewa: \u20AC", harga_sewa_eur_per_m2, "/m\u00B2<br>",
        "Rata-rata Listing: ", rata_rata_listing_airbnb
      ) else paste0(
        "<b>", kelompok_label, " (", tahun, ")</b><br>",
        "Rent: \u20AC", harga_sewa_eur_per_m2, "/m\u00B2<br>",
        "Avg. Listings: ", rata_rata_listing_airbnb
      ),
      hovertemplate = "%{text}<extra></extra>"
    ) %>%
      layout(
        title   = list(
          text = if (is_id) "Seluruh BSA vs Wilayah Airbnb Tinggi \u2014 Harga Sewa (\u20AC/m\u00B2)" else "All BSAs vs High Airbnb Areas \u2014 Rent Price (\u20AC/m\u00B2)",
          font = list(size = 13, color = clr_navy),
          y = 0.96, yanchor = "top"
        ),
        xaxis   = list(
          title = list(text = if (is_id) "Kelompok Wilayah \u2013 Tahun" else "Area Group \u2013 Year", standoff = 10),
          tickfont = list(size = 10),
          tickangle = 0
        ),
        yaxis   = list(title = if (is_id) "Harga Sewa (\u20AC/m\u00B2)" else "Rent Price (\u20AC/m\u00B2)"),
        legend  = list(orientation = "h", x = 0.5, xanchor = "center", y = 1.02, yanchor = "bottom"),
        plot_bgcolor  = "rgba(0,0,0,0)",
        paper_bgcolor = "rgba(0,0,0,0)",
        font    = list(family = "Segoe UI, Arial"),
        margin  = list(t = 85, b = 85, l = 60, r = 25)
      )
    fig %>% config(responsive = TRUE, displaylogo = FALSE, displayModeBar = FALSE)
  })

  output$dt_ekon <- renderDT({
    lang <- if (is.null(input$selected_lang)) "en" else input$selected_lang
    is_id <- identical(lang, "id")
    col_names <- if (is_id) {
      c("Kota", "Model", "Indikator Dampak", "Estimasi", "Satuan", "Signifikansi")
    } else {
      c("City", "Model", "Impact Indicator", "Estimate", "Unit", "Significance")
    }
    df04 %>%
      select(kota, metode_model, indikator_dampak, nilai_estimasi, satuan, signifikansi) %>%
      datatable(
        options  = list(pageLength = 10, scrollX = TRUE,
                        dom = "Blfrtip",
                        language = dt_lang_opt(is_id)),
        rownames = FALSE,
        class    = "stripe hover compact",
        colnames = col_names
      ) %>%
      formatStyle("nilai_estimasi",
        color = styleInterval(0, c(clr_coral, clr_teal)),
        fontWeight = "bold"
      ) %>%
      formatStyle("signifikansi",
        backgroundColor = styleEqual("p<0.01", "#d4edda"),
        color = styleEqual("tidak_signifikan", "#888")
      )
  })

  # ---------------------------------------------------------------------------
  # TAB 3: EVICTION CRISIS — SLIDER 4
  # ---------------------------------------------------------------------------

  df05_react <- reactive({
    rng <- if (is.null(input$slider_tahun_gusuran)) c(2013, 2018) else input$slider_tahun_gusuran
    df05 %>%
      filter(tahun >= rng[1],
             tahun <= rng[2])
  })

  output$plot_penggusuran_trend <- renderPlotly({
    df <- df05_react()
    is_id <- identical(input$selected_lang, "id")

    t1 <- if (is_id) "Total Penggusuran" else "Total Evictions"
    t2 <- if (is_id) "Penggusuran Sewa" else "Rent Evictions"
    t3 <- if (is_id) "Penggusuran Hipotek" else "Mortgage Evictions"

    max_y <- if (nrow(df) > 0) max(df$total_penggusuran_spanyol, na.rm = TRUE) else 70000
    min_x <- if (nrow(df) > 0) min(df$tahun, na.rm = TRUE) else 2013
    max_x <- if (nrow(df) > 0) max(2020.8, max(df$tahun, na.rm = TRUE) + 0.4) else 2020.8

    lbl_peuat <- if (is_id) "Regulasi PEUAT (2017)" else "PEUAT Regulation (2017)"
    lbl_covid <- if (is_id) "Pandemi COVID-19 (2020)" else "COVID-19 Pandemic (2020)"

    fig <- plot_ly(df, x = ~tahun) %>%
      add_trace(
        y    = ~total_penggusuran_spanyol,
        name = t1,
        type = "scatter", mode = "lines+markers",
        line   = list(color = clr_navy, width = 3),
        marker = list(size = 9, color = clr_navy),
        hovertemplate = if (is_id) "Tahun: %{x}<br>Total: %{y:,}<extra></extra>" else "Year: %{x}<br>Total: %{y:,}<extra></extra>"
      ) %>%
      add_trace(
        y    = ~penggusuran_sewa,
        name = t2,
        type = "scatter", mode = "lines+markers",
        line   = list(color = clr_coral, width = 3),
        marker = list(size = 9, color = clr_coral),
        fill   = "tozeroy", fillcolor = "rgba(224,90,71,0.12)",
        hovertemplate = if (is_id) "Tahun: %{x}<br>Sewa: %{y:,}<extra></extra>" else "Year: %{x}<br>Rent: %{y:,}<extra></extra>"
      ) %>%
      add_trace(
        y    = ~penggusuran_hipotek,
        name = t3,
        type = "scatter", mode = "lines+markers",
        line   = list(color = clr_gold, width = 3),
        marker = list(size = 9, color = clr_gold),
        fill   = "tozeroy", fillcolor = "rgba(233,196,106,0.12)",
        hovertemplate = if (is_id) "Tahun: %{x}<br>Hipotek: %{y:,}<extra></extra>" else "Year: %{x}<br>Mortgage: %{y:,}<extra></extra>"
      ) %>%
      layout(
        title  = list(
          text = if (is_id) "Tren Penggusuran di Spanyol (Rentang Tahun Terpilih)" else "Spain Eviction Trends (Filtered Year Range)",
          font = list(size = 14, color = clr_navy)
        ),
        xaxis  = list(
          title = list(text = if (is_id) "Tahun" else "Year", standoff = 15),
          dtick = 1,
          range = c(min_x - 0.3, max_x)
        ),
        yaxis  = list(
          title = if (is_id) "Jumlah Kasus Penggusuran" else "Number of Eviction Cases",
          tickformat = ",",
          range = c(0, max_y * 1.24)
        ),
        shapes = list(
          list(
            type = "line", x0 = 2017, x1 = 2017, y0 = 0, y1 = 1, yref = "paper",
            line = list(color = clr_indigo, width = 1.8, dash = "dash")
          ),
          list(
            type = "line", x0 = 2020, x1 = 2020, y0 = 0, y1 = 1, yref = "paper",
            line = list(color = clr_rose, width = 1.8, dash = "dash")
          )
        ),
        annotations = list(
          list(
            x = 2017, y = 0.98, yref = "paper", yanchor = "top", xanchor = "center",
            text = lbl_peuat, showarrow = FALSE,
            font = list(size = 10, color = clr_navy),
            bgcolor = "rgba(255,255,255,0.88)", bordercolor = "#d8cff0", borderwidth = 1, borderpad = 3
          ),
          list(
            x = 2020, y = 0.98, yref = "paper", yanchor = "top", xanchor = "center",
            text = lbl_covid, showarrow = FALSE,
            font = list(size = 10, color = "#9e2a3b"),
            bgcolor = "rgba(255,255,255,0.88)", bordercolor = "#f7bec4", borderwidth = 1, borderpad = 3
          )
        ),
        legend = list(orientation = "h", y = -0.28, x = 0.5, xanchor = "center"),
        hovermode = "x unified",
        plot_bgcolor  = "rgba(0,0,0,0)",
        paper_bgcolor = "rgba(0,0,0,0)",
        font   = list(family = "Segoe UI, Arial"),
        margin = list(t = 55, b = 70)
      )
    fig %>% config(responsive = TRUE, displaylogo = FALSE, displayModeBar = FALSE)
  })

  output$interp_gusuran <- renderUI({
    df  <- df05_react()
    is_id <- identical(input$selected_lang, "id")
    if (nrow(df) == 0) return(tags$p(if (is_id) "Silakan pilih rentang tahun yang valid." else "Please select a valid year range."))
    total_sum <- sum(df$total_penggusuran_spanyol, na.rm = TRUE)
    sewa_sum  <- sum(df$penggusuran_sewa, na.rm = TRUE)
    pct_sewa  <- round(sewa_sum / total_sum * 100, 1)
    if (is_id) {
      tags$div(
        tags$p(tags$b("Periode: "), input$slider_tahun_gusuran[1], "\u2013", input$slider_tahun_gusuran[2]),
        tags$p(tags$b("Total: "), format(total_sum, big.mark = ","), " kasus"),
        tags$p(tags$b("Terkait Sewa: "), format(sewa_sum, big.mark = ","), sprintf(" (%s%%)", pct_sewa)),
        tags$p(style = "color: #f43f5e; font-size:12px; font-weight:600;",
          if (pct_sewa > 55)
            "\u26A0\uFE0F Mayoritas penggusuran terkait sewa \u2014 menandakan krisis perumahan yang nyata."
          else
            "\U0001F4CA Penggusuran hipotek dan sewa relatif seimbang."
        )
      )
    } else {
      tags$div(
        tags$p(tags$b("Period: "), input$slider_tahun_gusuran[1], "\u2013", input$slider_tahun_gusuran[2]),
        tags$p(tags$b("Total: "), format(total_sum, big.mark = ","), " cases"),
        tags$p(tags$b("Rent-Based: "), format(sewa_sum, big.mark = ","), sprintf(" (%s%%)", pct_sewa)),
        tags$p(style = "color: #f43f5e; font-size:12px; font-weight:600;",
          if (pct_sewa > 55)
            "\u26A0\uFE0F Majority of evictions are rent-based \u2014 indicating housing market pressure."
          else
            "\U0001F4CA Mortgage and rent evictions are relatively balanced."
        )
      )
    }
  })

  output$plot_intervensi <- renderPlotly({
    is_id <- identical(input$selected_lang, "id")
    df_int <- df06 %>%
      filter(!grepl("Total", lembaga_atau_indikator)) %>%
      mutate(
        inst_label = case_when(
          grepl("2015", periode_tahun) & grepl("UCER", lembaga_atau_indikator) ~ if (is_id) "UCER Pemkot Barcelona (2015)" else "Barcelona UCER (2015)",
          grepl("2016", periode_tahun) & grepl("UCER", lembaga_atau_indikator) ~ if (is_id) "UCER Pemkot Barcelona (2016)" else "Barcelona UCER (2016)",
          grepl("2017", periode_tahun) & grepl("UCER", lembaga_atau_indikator) ~ if (is_id) "UCER Pemkot Barcelona (2017)" else "Barcelona UCER (2017)",
          grepl("PAH", lembaga_atau_indikator) ~ if (is_id) "PAH Barcelona (Stop Penggusuran)" else "PAH Barcelona (Stop Evictions)",
          grepl("Emergency", lembaga_atau_indikator) ~ if (is_id) "Komite Darurat Konsorsium Hunian" else "Consorci Housing Emergency Comm.",
          TRUE ~ gsub("_", " ", lembaga_atau_indikator)
        ),
        pct_selesai = ifelse(is.na(kasus_terselesaikan) | is.na(kasus_ditangani), NA,
                             round(kasus_terselesaikan / kasus_ditangani * 100, 1))
      )

    max_v <- max(c(df_int$kasus_ditangani, df_int$kasus_terselesaikan), na.rm = TRUE)

    fig <- plot_ly(df_int,
      x    = ~inst_label,
      type = "bar",
      name = if (is_id) "Kasus Ditangani" else "Cases Handled",
      y    = ~kasus_ditangani,
      marker = list(color = clr_teal, opacity = 0.85),
      text = ~format(kasus_ditangani, big.mark = ","),
      textposition = "outside",
      hovertemplate = if (is_id) "<b>%{x}</b><br>Ditangani: %{y:,}<extra></extra>" else "<b>%{x}</b><br>Handled: %{y:,}<extra></extra>"
    ) %>%
      add_trace(
        name = if (is_id) "Kasus Terselesaikan" else "Cases Resolved",
        y    = ~kasus_terselesaikan,
        marker = list(color = clr_sage, opacity = 0.9),
        text = ~ifelse(!is.na(kasus_terselesaikan), format(kasus_terselesaikan, big.mark = ","), ""),
        textposition = "outside",
        hovertemplate = if (is_id) "<b>%{x}</b><br>Selesai: %{y:,}<extra></extra>" else "<b>%{x}</b><br>Resolved: %{y:,}<extra></extra>"
      ) %>%
      layout(
        barmode = "group",
        title   = list(
          text = if (is_id) "Efektivitas Intervensi PAH & UCER Barcelona" else "PAH & UCER Barcelona Effectiveness",
          font = list(size = 13, color = clr_navy)
        ),
        xaxis   = list(title = "", tickangle = -15, tickfont = list(size = 10)),
        yaxis   = list(title = if (is_id) "Jumlah Kasus" else "Number of Cases", tickformat = ",", range = c(0, max_v * 1.22)),
        legend  = list(orientation = "h", y = -0.32, x = 0.5, xanchor = "center"),
        plot_bgcolor  = "rgba(0,0,0,0)",
        paper_bgcolor = "rgba(0,0,0,0)",
        font    = list(family = "Segoe UI, Arial"),
        margin  = list(t = 45, b = 90)
      )
    fig %>% config(responsive = TRUE, displaylogo = FALSE, displayModeBar = FALSE)
  })

  output$plot_barri_gotic <- renderPlotly({
    is_id <- identical(input$selected_lang, "id")
    df_alasan <- df07 %>%
      filter(kategori == "Alasan_Pindah_Warga_Gotic") %>%
      arrange(desc(nilai_utama)) %>%
      mutate(
        alasan_label = case_when(
          grepl("Kondisi Lingkungan Berubah", indikator_wilayah) ~ if (is_id) "Kondisi Lingkungan Berubah" else "Changed Neighborhood Conditions",
          grepl("Kombinasi", indikator_wilayah) ~ if (is_id) "Kombinasi Hunian & Lingkungan" else "Housing & Neighborhood Issues",
          grepl("Perumahan Murni", indikator_wilayah) ~ if (is_id) "Masalah Biaya Sewa / Kontrak" else "Rental & Contract Pressure",
          grepl("Alasan Lain", indikator_wilayah) ~ if (is_id) "Alasan Pribadi / Kerja" else "Personal / Work Reasons",
          TRUE ~ indikator_wilayah
        )
      )

    fig <- plot_ly(df_alasan,
      labels = ~alasan_label,
      values = ~nilai_utama,
      type   = "pie",
      hole   = 0.58,
      marker = list(
        colors = c(clr_rose, clr_indigo, clr_emerald, clr_gold),
        line   = list(color = "#fff", width = 2)
      ),
      textinfo   = "percent",
      hovertemplate = if (is_id) "<b>%{label}</b><br>%{value}% responden<extra></extra>" else "<b>%{label}</b><br>%{value}% of respondents<extra></extra>"
    ) %>%
      layout(
        title  = list(
          text = if (is_id) "Alasan Relokasi Warga Barri G\u00F2tic<br>(Survei N=220, 2015)" else "Reasons for Relocation \u2014 Barri G\u00F2tic<br>(Survey N=220, 2015)",
          x = 0.5, xanchor = "center",
          font = list(size = 13, color = clr_navy)
        ),
        legend = list(orientation = "h", x = 0.5, xanchor = "center", y = -0.15, yanchor = "top", font = list(size = 10.5)),
        plot_bgcolor  = "rgba(0,0,0,0)",
        paper_bgcolor = "rgba(0,0,0,0)",
        font   = list(family = "Segoe UI, Arial"),
        margin = list(t = 60, b = 95, l = 25, r = 25),
        annotations = list(list(
          text      = if (is_id) "Alasan<br>Relokasi" else "Reasons<br>for Moving",
          x         = 0.5, y = 0.5,
          showarrow = FALSE,
          font      = list(size = 11, color = clr_navy, family = "Segoe UI")
        ))
      )
    fig %>% config(responsive = TRUE, displaylogo = FALSE, displayModeBar = FALSE)
  })

  output$plot_peuat <- renderPlotly({
    is_id <- identical(input$selected_lang, "id")
    df_peuat <- df07 %>%
      filter(kategori %in% c("Gelembung_Sewa_dan_PEUAT", "Penetrasi_Airbnb_2015")) %>%
      filter(!is.na(nilai_utama)) %>%
      mutate(
        is_pct = grepl("persen", satuan_utama),
        indikator_clean = case_when(
          grepl("Kota Barcelona", indikator_wilayah) ~ if (is_id) "Barcelona<br>(2015)" else "Barcelona<br>(2015)",
          grepl("Barri Gotic", indikator_wilayah) ~ "Barri G\u00F2tic<br>(2015)",
          grepl("Listing Inside Airbnb", indikator_wilayah) ~ if (is_id) "Airbnb<br>(Des 2016)" else "Airbnb<br>(Dec 2016)",
          grepl("Kenaikan Harga Sewa", indikator_wilayah) ~ if (is_id) "Kenaikan Sewa<br>(2013\u201316)" else "Rent Surge<br>(2013\u201316)",
          grepl("Penyewa Menghabiskan", indikator_wilayah) ~ if (is_id) "Beban Sewa<br>(>40% Pend.)" else "Rent Burden<br>(>40% Inc.)",
          grepl("Zona 1", indikator_wilayah) ~ if (is_id) "PEUAT Zona 1<br>(Nol Tumbuh)" else "PEUAT Zone 1<br>(Zero Growth)",
          grepl("Zona 2", indikator_wilayah) ~ if (is_id) "PEUAT Zona 2<br>(Pemeliharaan)" else "PEUAT Zone 2<br>(Maintenance)",
          TRUE ~ gsub("_", " ", indikator_wilayah)
        ),
        satuan_clean = case_when(
          grepl("unit_listing", satuan_utama) ~ if (is_id) "unit" else "listings",
          grepl("persen_kenaikan", satuan_utama) ~ "%",
          grepl("persen_penyewa", satuan_utama) ~ "%",
          grepl("total_listing", satuan_utama) ~ if (is_id) "listing" else "listings",
          grepl("persen_lebih", satuan_utama) ~ "%",
          grepl("persen_rasio", satuan_utama) ~ "%",
          TRUE ~ satuan_utama
        )
      )

    x_levels <- if (is_id) {
      c("Barcelona<br>(2015)", "Barri G\u00F2tic<br>(2015)", "Airbnb<br>(Des 2016)",
        "Kenaikan Sewa<br>(2013\u201316)", "Beban Sewa<br>(>40% Pend.)",
        "PEUAT Zona 1<br>(Nol Tumbuh)", "PEUAT Zona 2<br>(Pemeliharaan)")
    } else {
      c("Barcelona<br>(2015)", "Barri G\u00F2tic<br>(2015)", "Airbnb<br>(Dec 2016)",
        "Rent Surge<br>(2013\u201316)", "Rent Burden<br>(>40% Inc.)",
        "PEUAT Zone 1<br>(Zero Growth)", "PEUAT Zone 2<br>(Maintenance)")
    }
    df_peuat$indikator_clean <- factor(df_peuat$indikator_clean, levels = x_levels)

    df_units <- df_peuat %>% filter(!is_pct)
    df_pct   <- df_peuat %>% filter(is_pct)

    max_units <- max(df_units$nilai_utama, na.rm = TRUE)
    max_pct   <- max(df_pct$nilai_utama, na.rm = TRUE)

    fig <- plot_ly() %>%
      add_trace(
        data = df_units,
        x    = ~indikator_clean,
        y    = ~nilai_utama,
        type = "bar",
        name = if (is_id) "Penetrasi & Listing Airbnb (Unit)" else "Airbnb Penetration (Units)",
        marker = list(color = clr_teal, opacity = 0.9),
        text  = ~format(nilai_utama, big.mark = ","),
        textposition = "outside",
        textfont = list(size = 10, color = clr_navy),
        hovertemplate = if (is_id) "<b>%{x}</b><br>Jumlah: %{y:,} listing<extra></extra>" else "<b>%{x}</b><br>Count: %{y:,} listings<extra></extra>"
      ) %>%
      add_trace(
        data = df_pct,
        x    = ~indikator_clean,
        y    = ~nilai_utama,
        yaxis = "y2",
        type = "bar",
        name = if (is_id) "Gelembung Sewa & PEUAT (%)" else "Rental Bubble & PEUAT (%)",
        marker = list(color = clr_coral, opacity = 0.9),
        text  = ~paste0(nilai_utama, "%"),
        textposition = "outside",
        textfont = list(size = 10, color = clr_navy),
        hovertemplate = if (is_id) "<b>%{x}</b><br>Persentase: %{y}%<extra></extra>" else "<b>%{x}</b><br>Percentage: %{y}%<extra></extra>"
      ) %>%
      layout(
        barmode = "overlay",
        title   = list(
          text = if (is_id) "Kebijakan PEUAT & Gelembung Sewa<br>di Barcelona" else "PEUAT Policy & Rent Bubble<br>in Barcelona",
          x = 0.5, xanchor = "center", y = 0.96, yanchor = "top",
          font = list(size = 13, color = clr_navy)
        ),
        xaxis   = list(
          title = "",
          tickangle = -45,
          tickfont = list(size = 9.5),
          categoryorder = "array",
          categoryarray = x_levels
        ),
        yaxis   = list(
          title = if (is_id) "Jumlah Listing (Unit)" else "Listings (Units)",
          range = c(0, max_units * 1.25),
          tickformat = ","
        ),
        yaxis2  = list(
          title = if (is_id) "Persentase (%)" else "Percentage (%)",
          overlaying = "y",
          side = "right",
          range = c(0, max_pct * 1.3),
          ticksuffix = "%",
          showgrid = FALSE
        ),
        legend  = list(orientation = "h", x = 0.5, xanchor = "center", y = 1.02, yanchor = "bottom", font = list(size = 10)),
        plot_bgcolor  = "rgba(0,0,0,0)",
        paper_bgcolor = "rgba(0,0,0,0)",
        font    = list(family = "Segoe UI, Arial"),
        margin  = list(t = 85, b = 115, l = 55, r = 55)
      )
    fig %>% config(responsive = TRUE, displaylogo = FALSE, displayModeBar = FALSE)
  })

  # ---------------------------------------------------------------------------
  # TAB 4: SPATIAL VULNERABILITY LAB — SLIDER 5, 6, 7
  # ---------------------------------------------------------------------------

  df09_filtered <- reactive({
    sp <- if (is.null(input$slider_profit)) 0 else input$slider_profit
    su <- if (is.null(input$slider_pengangguran)) 50 else input$slider_pengangguran
    sk <- if (is.null(input$slider_kepadatan)) 0 else input$slider_kepadatan
    df09 %>%
      filter(
        profitabilitas_sewa_wisata_vs_tradisional_persen >= sp,
        tingkat_pengangguran_persen                      <= su,
        kepadatan_hunian_wisata_persen                   >= sk
      )
  })

  output$interp_filter_lab <- renderUI({
    df_f <- df09_filtered()
    total  <- nrow(df09)
    n_fil  <- nrow(df_f)
    pct    <- round(n_fil / total * 100, 1)
    avg_prof <- if (n_fil > 0) round(mean(df_f$profitabilitas_sewa_wisata_vs_tradisional_persen), 1) else NA
    is_id <- identical(input$selected_lang, "id")
    if (is_id) {
      tags$div(
        tags$p(tags$b("Tract Aktif: "), n_fil, " / ", total, sprintf(" (%.1f%%)", pct)),
        tags$p(tags$b("Rata-rata Profitabilitas: "), if (!is.na(avg_prof)) paste0(avg_prof, "%") else "\u2014"),
        tags$p(style = "color: #2a9d8f; font-size:11.5px;",
          if (pct < 30) "\U0001F50E Filter sangat ketat \u2014 sedikit tract risiko tinggi teridentifikasi."
          else if (pct < 70) "\U0001F4CA Filter moderat \u2014 subset relevan teridentifikasi."
          else "\u26A0\uFE0F Filter longgar \u2014 menampilkan hampir semua tract."
        )
      )
    } else {
      tags$div(
        tags$p(tags$b("Active Tracts: "), n_fil, " / ", total, sprintf(" (%.1f%%)", pct)),
        tags$p(tags$b("Avg. Profitability: "), if (!is.na(avg_prof)) paste0(avg_prof, "%") else "\u2014"),
        tags$p(style = "color: #2a9d8f; font-size:11.5px;",
          if (pct < 30) "\U0001F50E Very strict filter \u2014 few high-risk tracts identified."
          else if (pct < 70) "\U0001F4CA Moderate filter \u2014 relevant subset identified."
          else "\u26A0\uFE0F Loose filter \u2014 showing nearly all tracts."
        )
      )
    }
  })

  output$plot_bubble_kerentanan <- renderPlotly({
    df_f <- df09_filtered()
    if (nrow(df_f) == 0) {
      return(plotly_empty(type = "scatter", mode = "markers") %>%
               layout(title = list(text = "No data with current filters",
                                   font = list(color = "#999"))))
    }

    if (nrow(df_f) >= 3) {
      lm_fit  <- lm(evolusi_populasi_2015_2018_persen ~ kepadatan_hunian_wisata_persen, data = df_f)
      x_range <- seq(min(df_f$kepadatan_hunian_wisata_persen), max(df_f$kepadatan_hunian_wisata_persen), length.out = 50)
      y_range <- predict(lm_fit, newdata = data.frame(kepadatan_hunian_wisata_persen = x_range))
    }

    fig <- plot_ly(df_f,
      x    = ~kepadatan_hunian_wisata_persen,
      y    = ~evolusi_populasi_2015_2018_persen,
      type = "scatter",
      mode = "markers",
      size = ~profitabilitas_sewa_wisata_vs_tradisional_persen,
      sizes = c(8, 60),
      color = ~tingkat_pengangguran_persen,
      colors = c(clr_sage, clr_gold, clr_rose),
      marker = list(opacity = 0.78, line = list(color = "#fff", width = 1)),
      text  = ~paste0(
        "Census Tract: ", census_tract, "<br>",
        "Profitability: ", profitabilitas_sewa_wisata_vs_tradisional_persen, "%<br>",
        "Unemployment: ", tingkat_pengangguran_persen, "%<br>",
        "Tourism Density: ", kepadatan_hunian_wisata_persen, "%<br>",
        "Population Evolution: ", evolusi_populasi_2015_2018_persen, "%"
      ),
      hovertemplate = "%{text}<extra></extra>"
    )

    if (nrow(df_f) >= 3) {
      fig <- fig %>%
        add_trace(
          x    = x_range,
          y    = y_range,
          type = "scatter", mode = "lines",
          line = list(color = clr_navy, dash = "dash", width = 2),
          name = "Trend Line",
          inherit = FALSE,
          hovertemplate = "Trend<extra></extra>"
        )
    }

    fig <- fig %>%
      layout(
        title  = list(
          text = paste0("Spatial Vulnerability Bubble Plot \u2014 ", nrow(df_f), " Selected Census Tracts (Seville)"),
          font = list(size = 14, color = clr_navy)
        ),
        xaxis  = list(title = "Tourism Housing Density (%)", ticksuffix = "%"),
        yaxis  = list(title = "Population Evolution 2015\u20132018 (%)", ticksuffix = "%",
                      zeroline = TRUE, zerolinecolor = "#ccc"),
        coloraxis = list(colorbar = list(title = "Unemployment (%)")),
        plot_bgcolor  = "rgba(0,0,0,0)",
        paper_bgcolor = "rgba(0,0,0,0)",
        font   = list(family = "Segoe UI, Arial"),
        margin = list(t = 55)
      )
    fig %>% config(responsive = TRUE, displaylogo = FALSE, displayModeBar = FALSE)
  })

  output$plot_hotel_roe <- renderPlotly({
    df_hotel <- df08 %>%
      filter(!grepl("Total", kategori_bintang)) %>%
      mutate(
        bintang_label = gsub("_", " ", kategori_bintang),
        roe_val       = as.numeric(roe_2013_persen)
      ) %>%
      filter(!is.na(roe_val))

    fig <- plot_ly(df_hotel,
      x    = ~bintang_label,
      y    = ~roe_val,
      type = "bar",
      marker = list(
        color = c(clr_sage, clr_emerald, clr_gold, clr_rose, clr_indigo)[seq_len(nrow(df_hotel))],
        opacity = 0.88
      ),
      text = ~paste0(roe_val, "%"),
      textposition = "outside",
      hovertemplate = "<b>%{x}</b><br>ROE 2013: %{y:.2f}%<extra></extra>"
    ) %>%
      layout(
        title  = list(text = "Hotel ROE by Star Rating \u2014 Barcelona 2013",
                      font = list(size = 13, color = clr_navy)),
        xaxis  = list(title = "Star Rating"),
        yaxis  = list(title = "ROE (%)", ticksuffix = "%"),
        plot_bgcolor  = "rgba(0,0,0,0)",
        paper_bgcolor = "rgba(0,0,0,0)",
        font   = list(family = "Segoe UI, Arial"),
        margin = list(t = 45, b = 20)
      )
    fig %>% config(responsive = TRUE, displaylogo = FALSE, displayModeBar = FALSE)
  })

  output$plot_hotel_pendapatan <- renderPlotly({
    df_hotel2 <- df08 %>%
      filter(!grepl("Total", kategori_bintang)) %>%
      mutate(
        bintang_label = gsub("_", " ", kategori_bintang),
        perub_pend    = as.numeric(perubahan_pendapatan_2008_2013_persen)
      ) %>%
      filter(!is.na(perub_pend))

    cols <- ifelse(df_hotel2$perub_pend >= 0, clr_teal, clr_coral)

    fig <- plot_ly(df_hotel2,
      x    = ~bintang_label,
      y    = ~perub_pend,
      type = "bar",
      marker = list(color = cols, opacity = 0.9),
      text = ~paste0(ifelse(perub_pend >= 0, "+", ""), perub_pend, "%"),
      textposition = "outside",
      hovertemplate = "<b>%{x}</b><br>Revenue Change: %{y:.2f}%<extra></extra>"
    ) %>%
      layout(
        title  = list(text = "Hotel Revenue Change 2008\u20132013 (%)",
                      font = list(size = 13, color = clr_navy)),
        xaxis  = list(title = "Star Rating"),
        yaxis  = list(title = "Change (%)", ticksuffix = "%",
                      zeroline = TRUE, zerolinecolor = "#aaa"),
        shapes = list(list(type="line", x0=-0.5, x1=4.5, y0=0, y1=0,
                           line = list(color="#999", width=1, dash="dot"))),
        plot_bgcolor  = "rgba(0,0,0,0)",
        paper_bgcolor = "rgba(0,0,0,0)",
        font   = list(family = "Segoe UI, Arial"),
        margin = list(t = 45, b = 20)
      )
    fig %>% config(responsive = TRUE, displaylogo = FALSE, displayModeBar = FALSE)
  })

  # ---------------------------------------------------------------------------
  # TAB 5: DATA EXPLORATION & CSV DOWNLOAD — SLIDER 8
  # ---------------------------------------------------------------------------

  csv_data_react <- reactive({
    fname <- if (is.null(input$sel_csv_explore) || !nzchar(input$sel_csv_explore)) {
      unname(all_csv_files[1])
    } else {
      input$sel_csv_explore
    }
    read_csv_flex(fname)
  })

  output$dt_explore <- renderDT({
    df  <- csv_data_react()
    is_id <- identical(input$selected_lang, "id")
    n_lim <- if (is.null(input$slider_baris)) 20 else input$slider_baris
    n   <- min(n_lim, nrow(df))
    df_show <- head(df, n)
    datatable(
      df_show,
      options  = list(scrollX = TRUE, pageLength = 20,
                      dom      = "Blfrtip",
                      language = dt_lang_opt(is_id)),
      rownames = FALSE,
      class    = "stripe hover compact"
    )
  })

  output$info_dataset <- renderUI({
    df <- csv_data_react()
    is_id <- identical(input$selected_lang, "id")
    n_lim <- if (is.null(input$slider_baris)) 20 else input$slider_baris
    n_disp <- min(n_lim, nrow(df))
    if (is_id) {
      tags$div(
        style = "font-size: 12px; color: #555; padding-top: 6px;",
        tags$b(nrow(df)), " baris \u00D7 ", tags$b(ncol(df)), " kolom",
        tags$br(),
        tags$span(style = "color: #2a9d8f;",
          paste0("Menampilkan ", n_disp, " baris")
        )
      )
    } else {
      tags$div(
        style = "font-size: 12px; color: #555; padding-top: 6px;",
        tags$b(nrow(df)), " rows \u00D7 ", tags$b(ncol(df)), " columns",
        tags$br(),
        tags$span(style = "color: #2a9d8f;",
          paste0("Displaying ", n_disp, " rows")
        )
      )
    }
  })

  output$btn_download <- downloadHandler(
    filename = function() {
      fname <- if (is.null(input$sel_csv_explore) || !nzchar(input$sel_csv_explore)) {
        unname(all_csv_files[1])
      } else {
        input$sel_csv_explore
      }
      paste0("export_", gsub(".csv", "", basename(fname), fixed = TRUE), "_", Sys.Date(), ".csv")
    },
    content = function(file) {
      write.csv(csv_data_react(), file, row.names = FALSE)
    }
  )

  output$btn_download_report <- downloadHandler(
    filename = function() {
      paste0("GentriDash_Executive_Summary_", Sys.Date(), ".html")
    },
    content = function(file) {
      is_id <- identical(input$selected_lang, "id")
      e <- ekon_react()
      df_cur <- csv_data_react()
      fname <- if (is.null(input$sel_csv_explore) || !nzchar(input$sel_csv_explore)) unname(all_csv_files[1]) else input$sel_csv_explore
      choices_vec <- if (is_id) all_csv_files_id else all_csv_files
      ds_idx <- match(fname, choices_vec)
      ds_name <- if (!is.na(ds_idx)) names(choices_vec)[ds_idx] else fname

      title_txt <- if (is_id) "Ringkasan Eksekutif & Skenario Simulasi — GentriDash Barcelona" else "Executive Summary & Simulation Scenario — GentriDash Barcelona"
      gen_txt   <- if (is_id) paste("Dibuat pada:", format(Sys.time(), "%Y-%m-%d %H:%M")) else paste("Generated on:", format(Sys.time(), "%Y-%m-%d %H:%M"))
      sec1_hdr  <- if (is_id) "1. Ringkasan Statistik Empiris Utama (Sintesis 10 Jurnal, 2015–2023)" else "1. Key Empirical Statistics Summary (10 Journals, 2015–2023)"
      sec2_hdr  <- if (is_id) "2. Skenario Simulator Ekonometrika Aktif (Garcia-López et al., 2020)" else "2. Active Econometric Simulation Scenario (Garcia-López et al., 2020)"
      sec3_hdr  <- if (is_id) "3. Dataset Eksplorasi Terpilih" else "3. Selected Exploration Dataset"

      html_lines <- c(
        "<!DOCTYPE html>",
        "<html lang='en'>",
        "<head>",
        "<meta charset='UTF-8'>",
        paste0("<title>", title_txt, "</title>"),
        "<style>",
        "body { font-family: 'Segoe UI', Arial, sans-serif; background: #fdf8f5; color: #3d3450; margin: 0; padding: 32px; }",
        ".container { max-width: 860px; margin: 0 auto; background: #ffffff; border-radius: 18px; padding: 32px; border: 1px solid #e8dff5; box-shadow: 0 8px 30px rgba(92,74,114,0.08); }",
        "h1 { color: #5c4a72; font-size: 22px; margin-top: 0; border-bottom: 3px solid #f4a0aa; padding-bottom: 10px; }",
        "h2 { color: #7b68a0; font-size: 16px; margin-top: 24px; }",
        ".meta { color: #8b7fa8; font-size: 12px; margin-bottom: 20px; }",
        "table { width: 100%; border-collapse: collapse; margin-top: 10px; font-size: 13px; }",
        "th, td { text-align: left; padding: 10px 12px; border-bottom: 1px solid #f0eaf8; }",
        "th { background: #f5f0ff; color: #5c4a72; font-weight: 700; }",
        ".badge { display: inline-block; padding: 3px 10px; border-radius: 12px; background: #e8f8f5; color: #0e6251; font-weight: 700; font-size: 12px; }",
        ".footer { margin-top: 28px; font-size: 11.5px; color: #8b7fa8; text-align: center; border-top: 1px solid #f0eaf8; padding-top: 12px; }",
        "</style>",
        "</head>",
        "<body>",
        "<div class='container'>",
        paste0("<h1>", title_txt, "</h1>"),
        paste0("<div class='meta'>", gen_txt, "</div>"),
        paste0("<h2>", sec1_hdr, "</h2>"),
        "<table>",
        paste0("<tr><th>", if (is_id) "Indikator" else "Indicator", "</th><th>", if (is_id) "Nilai Empiris" else "Empirical Value", "</th><th>", if (is_id) "Sumber" else "Source", "</th></tr>"),
        paste0("<tr><td>", if (is_id) "Listing Airbnb di Barcelona (2015)" else "Airbnb Listings in Barcelona (2015)", "</td><td><span class='badge'>16,951 (2.06%)</span></td><td>Cocola Gant (2016)</td></tr>"),
        paste0("<tr><td>", if (is_id) "Kesenjangan Tarif Wisata vs Sewa Lokal" else "Tourism vs Long-Term Rent Gap", "</td><td><span class='badge'>6.5x (€71 vs €11/day)</span></td><td>Garcia-López et al. (2020)</td></tr>"),
        paste0("<tr><td>", if (is_id) "Total Penggusuran Resmi (2013–2018)" else "Total Court Evictions (2013–2018)", "</td><td><span class='badge'>17,841 (83% rent)</span></td><td>CGPJ / Gabriele D'Adda</td></tr>"),
        paste0("<tr><td>", if (is_id) "Elastisitas Sewa per 100 Listing" else "Rent Elasticity per 100 Listings", "</td><td><span class='badge'>+3.5%</span></td><td>Garcia-López et al. (2020)</td></tr>"),
        paste0("<tr><td>", if (is_id) "Listing Ilegal Ditertibkan PEUAT" else "Unlicensed Listings Sanctioned (PEUAT)", "</td><td><span class='badge'>9,600+</span></td><td>Blanco-Romero et al. (2018)</td></tr>"),
        paste0("<tr><td>", if (is_id) "Tingkat Resolusi Kasus PAH" else "PAH Eviction Resolution Rate", "</td><td><span class='badge'>91.35%</span></td><td>Gabriele D'Adda</td></tr>"),
        "</table>",
        paste0("<h2>", sec2_hdr, "</h2>"),
        "<table>",
        paste0("<tr><th>", if (is_id) "Parameter / Output Simulasi" else "Simulation Parameter / Output", "</th><th>", if (is_id) "Nilai Proyeksi" else "Projected Value", "</th></tr>"),
        paste0("<tr><td>", if (is_id) "Tambahan Listing Airbnb per Wilayah/BSA" else "Additional Airbnb Listings per BSA", "</td><td>", e$n_listing, "</td></tr>"),
        paste0("<tr><td>", if (is_id) "Sewa Awal Penduduk" else "Initial Resident Rent", "</td><td>€", format(e$sewa_awal, big.mark = ","), "/mo</td></tr>"),
        paste0("<tr><td>", if (is_id) "Proyeksi Kenaikan Harga Sewa" else "Projected Rent Increase", "</td><td>+", e$delta_sewa, "% (€", format(e$sewa_baru, big.mark = ","), "/mo, +€", format(e$sewa_tambahan, big.mark = ","), ")</td></tr>"),
        paste0("<tr><td>", if (is_id) "Proyeksi Kenaikan Harga Transaksi" else "Projected Transaction Price Increase", "</td><td>+", e$delta_trans, "%</td></tr>"),
        paste0("<tr><td>", if (is_id) "Proyeksi Penurunan Rumah Tangga Warga" else "Projected Resident Household Decline", "</td><td>", e$delta_rt, "%</td></tr>"),
        "</table>",
        paste0("<h2>", sec3_hdr, "</h2>"),
        paste0("<p style='font-size:13px;'><b>", ds_name, "</b> — ", nrow(df_cur), " ", if (is_id) "baris" else "rows", " × ", ncol(df_cur), " ", if (is_id) "kolom" else "columns", "</p>"),
        "<div class='footer'>GentriDash Barcelona — Soft Sakura Edition v3.0</div>",
        "</div>",
        "</body>",
        "</html>"
      )
      writeLines(html_lines, con = file, useBytes = TRUE)
    }
  )

  output$dt_metadata <- renderDT({
    lang <- if (is.null(input$selected_lang)) "en" else input$selected_lang
    is_id <- identical(lang, "id")
    if (is_id) {
      desc_list <- c(
        "Panel 92 lingkungan Amsterdam & 73 BSA Barcelona (2017 & 2019)",
        "Perbandingan listing, tarif & sewa jangka panjang di 4 kota global",
        "Statistik BSA Barcelona: Rata-rata Kota vs Area Konsentrasi Airbnb (2012 & 2016)",
        "Estimasi dampak ekonometrika Airbnb \u2013 4 model regresi",
        "Tren total kasus penggusuran di Spanyol berdasarkan kategori (2013\u20132018)",
        "Efektivitas intervensi penanganan penggusuran PAH & UCER di Barcelona",
        "Demografi Barri G\u00F2tic, alasan relokasi warga, & kebijakan zonasi PEUAT",
        "ROE hotel dan pertumbuhan pendapatan berdasarkan kelas bintang, Barcelona (2008\u20132013)",
        "51 census tracts di Seville: kerentanan sosio-spasial akibat sewa wisata",
        "Ekonomi kolaboratif: HomeExchange, Airbnb Berlin, Addiopizzo Travel"
      )
      col_names <- c("No", "Berkas CSV", "Deskripsi", "Baris", "Kolom", "Sumber Jurnal")
    } else {
      desc_list <- c(
        "Panel of 92 Amsterdam neighborhoods & 73 Barcelona BSAs (2017 & 2019)",
        "Listings, rates & long-term rent comparison across 4 global cities",
        "Barcelona BSA Statistics: All vs High Airbnb Areas (2012 & 2016)",
        "Econometric impact estimation of Airbnb \u2013 4 regression models",
        "Spain total eviction trends by category (2013\u20132018)",
        "PAH & UCER intervention effectiveness in Barcelona",
        "Barri G\u00F2tic demographics, relocation reasons, & PEUAT policy",
        "Hotel ROE and revenue by star rating, Barcelona (2008\u20132013)",
        "51 Seville census tracts: socio-spatial tourism vulnerability",
        "Collaborative economy: HomeExchange, Airbnb Berlin, Addiopizzo Travel"
      )
      col_names <- c("No", "CSV File", "Description", "Rows", "Cols", "Source Journal")
    }
    meta <- data.frame(
      No     = 1:10,
      File   = c("01_perbandingan_amsterdam_barcelona_panel.csv",
                 "02_perbandingan_airbnb_kota_global_2015.csv",
                 "03_statistik_bsa_barcelona_2012_2016.csv",
                 "04_estimasi_dampak_ekonometrika_airbnb.csv",
                 "05_tren_penggusuran_spanyol_2013_2018.csv",
                 "06_krisis_hunian_dan_intervensi_barcelona.csv",
                 "07_gentrifikasi_barri_gotic_dan_zonasi_barcelona.csv",
                 "08_performa_sektor_hotel_barcelona_2008_2013.csv",
                 "09_kerentanan_sosial_51_census_tracts_seville.csv",
                 "10_ekonomi_kolaboratif_dan_pariwisata_etis.csv"),
      Description = desc_list,
      Rows = sapply(list(df01,df02,df03,df04,df05,df06,df07,df08,df09,df10), nrow),
      Cols = sapply(list(df01,df02,df03,df04,df05,df06,df07,df08,df09,df10), ncol),
      Journal = c(
        "Valente et al. (2023) \u2013 Cities",
        "Garcia-Lopez et al. (2020) \u2013 J. of Urban Economics",
        "Garcia-Lopez et al. (2020) \u2013 J. of Urban Economics",
        "Garcia-Lopez et al. (2020) + Valente et al. (2023)",
        "Gabriele D'Adda (CGPJ)",
        "Gabriele D'Adda",
        "Cocola-Gant et al. (2015\u20132020) + Blanco-Romero et al. (2018)",
        "Aznar et al. (2017) \u2013 Intangible Capital",
        "Minguez et al. (2019) \u2013 Sustainability",
        "Russo & Quaglieri (2016)"
      ),
      stringsAsFactors = FALSE
    )
    datatable(
      meta,
      options  = list(pageLength = 10, scrollX = TRUE, dom = "tp",
                      language = dt_lang_opt(is_id)),
      rownames = FALSE,
      class    = "stripe hover compact",
      colnames = col_names
    ) %>%
      formatStyle("No", fontWeight = "bold", color = clr_navy) %>%
      formatStyle("Rows", textAlign = "center", color = clr_teal, fontWeight = "bold") %>%
      formatStyle("Cols", textAlign = "center", color = clr_coral, fontWeight = "bold")
  })

  # ---------------------------------------------------------------------------
  # TAB 6: DESCRIPTIVE REGRESSION ANALYSIS (NEW)
  # ---------------------------------------------------------------------------

  # Get the selected dataset with STRICT numeric filtering
  reg_data <- reactive({
    req(input$reg_dataset)
    df_raw <- switch(input$reg_dataset,
      "df09" = df09 %>% select(-any_of(c("sumber_jurnal", "census_tract"))),
      "df01" = df01 %>% select(-any_of(c("sumber_jurnal", "kota", "variabel"))),
      df09
    )
    # Strictly numeric columns only
    df_num <- df_raw %>% select(where(is.numeric))
    # Exclude non-substantive ID / indexing columns
    df_num <- df_num[, !(names(df_num) %in% c("No", "id", "index")), drop = FALSE]
    df_num
  })

  # Column name mapping for display
  col_labels <- function(colname, lang = "en") {
    if (identical(lang, "id")) {
      label_map <- c(
        evolusi_populasi_2015_2018_persen = "Evolusi Populasi 2015-2018 (%)",
        populasi_lansia_65_plus_persen = "Populasi Lansia 65+ (%)",
        populasi_dewasa_muda_20_35_persen = "Dewasa Muda 20-35 (%)",
        populasi_dewasa_35_50_persen = "Dewasa 35-50 (%)",
        populasi_imigran_persen = "Populasi Imigran (%)",
        tingkat_pengangguran_persen = "Tingkat Pengangguran (%)",
        kepadatan_hunian_wisata_persen = "Kepadatan Hunian Wisata (%)",
        profitabilitas_sewa_wisata_vs_tradisional_persen = "Profitabilitas Sewa Wisata (%)",
        n_observasi = "Observasi (n)",
        mean = "Rata-rata",
        min = "Min",
        max = "Maks",
        sd = "Standar Deviasi",
        tahun = "Tahun",
        jumlah_lingkungan_n = "Jumlah Lingkungan"
      )
    } else {
      label_map <- c(
        evolusi_populasi_2015_2018_persen = "Population Evolution 2015-2018 (%)",
        populasi_lansia_65_plus_persen = "Elderly Population 65+ (%)",
        populasi_dewasa_muda_20_35_persen = "Young Adults 20-35 (%)",
        populasi_dewasa_35_50_persen = "Adults 35-50 (%)",
        populasi_imigran_persen = "Immigrant Population (%)",
        tingkat_pengangguran_persen = "Unemployment Rate (%)",
        kepadatan_hunian_wisata_persen = "Tourism Housing Density (%)",
        profitabilitas_sewa_wisata_vs_tradisional_persen = "Tourism Rental Profitability (%)",
        n_observasi = "Observations (n)",
        mean = "Mean",
        min = "Min",
        max = "Max",
        sd = "Std. Deviation",
        tahun = "Year",
        jumlah_lingkungan_n = "Number of Neighborhoods"
      )
    }
    ifelse(colname %in% names(label_map), label_map[colname], colname)
  }

  # Dynamic Y variable selector
  output$reg_y_ui <- renderUI({
    df <- reg_data()
    req(ncol(df) > 1)
    lang <- if (is.null(input$selected_lang)) "en" else input$selected_lang
    choices <- setNames(names(df), sapply(names(df), function(x) col_labels(x, lang)))
    default_y <- if ("evolusi_populasi_2015_2018_persen" %in% names(df)) {
      "evolusi_populasi_2015_2018_persen"
    } else if ("harga_sewa_bulanan_eur" %in% names(df)) {
      "harga_sewa_bulanan_eur"
    } else {
      names(df)[1]
    }
    selectInput("reg_y",
      label = if (identical(lang, "id")) "\U0001F3AF Variabel Dependen (Y):" else "\U0001F3AF Dependent Variable (Y):",
      choices = choices,
      selected = default_y
    )
  })

  # Dynamic X variable selector (strictly setdiff to prevent X == Y)
  output$reg_x_ui <- renderUI({
    req(input$reg_y)
    df <- reg_data()
    lang <- if (is.null(input$selected_lang)) "en" else input$selected_lang
    # STRICT setdiff: guaranteed X cannot contain Y
    avail <- setdiff(names(df), input$reg_y)
    req(length(avail) > 0)
    choices <- setNames(avail, sapply(avail, function(x) col_labels(x, lang)))
    selectInput("reg_x",
      label = if (identical(lang, "id")) "\U0001F4CA Variabel Independen (X):" else "\U0001F4CA Independent Variables (X):",
      choices = choices,
      multiple = TRUE,
      selected = avail[1]
    )
  })

  # Descriptive Statistics Table
  output$dt_desc_stats <- renderDT({
    req(input$reg_y, input$reg_x)
    df <- reg_data()
    vars <- c(input$reg_y, input$reg_x)
    vars <- vars[vars %in% names(df)]
    lang <- if (is.null(input$selected_lang)) "en" else input$selected_lang
    is_id <- identical(lang, "id")

    desc <- data.frame(
      Variable = sapply(vars, function(x) col_labels(x, lang)),
      N = sapply(df[vars], function(x) sum(!is.na(x))),
      Mean = sapply(df[vars], function(x) round(mean(x, na.rm = TRUE), 3)),
      Median = sapply(df[vars], function(x) round(median(x, na.rm = TRUE), 3)),
      Std.Dev = sapply(df[vars], function(x) round(sd(x, na.rm = TRUE), 3)),
      Min = sapply(df[vars], function(x) round(min(x, na.rm = TRUE), 3)),
      Max = sapply(df[vars], function(x) round(max(x, na.rm = TRUE), 3)),
      Skewness = sapply(df[vars], function(x) {
        n <- sum(!is.na(x))
        m <- mean(x, na.rm = TRUE)
        s <- sd(x, na.rm = TRUE)
        if (s == 0 || n < 3) return(NA)
        round((sum((x[!is.na(x)] - m)^3) / n) / s^3, 3)
      }),
      stringsAsFactors = FALSE,
      row.names = NULL
    )

    col_names <- if (is_id) {
      c("Variabel", "N", "Rata-rata", "Median", "Standar Deviasi", "Min", "Maks", "Kemencengan (Skewness)")
    } else {
      c("Variable", "N", "Mean", "Median", "Std.Dev", "Min", "Max", "Skewness")
    }

    datatable(desc,
      options = list(dom = "t", pageLength = 20, scrollX = TRUE,
                     language = dt_lang_opt(is_id)),
      rownames = FALSE,
      class = "stripe hover compact",
      colnames = col_names
    ) %>%
      formatStyle("Mean", fontWeight = "bold", color = clr_navy) %>%
      formatStyle("Std.Dev", color = clr_indigo)
  })

  # Regression model with validated independent variables
  reg_model <- reactive({
    req(input$reg_y, input$reg_x)
    y_var <- input$reg_y
    # Strict validation: prevent X from containing Y
    x_vars <- setdiff(input$reg_x, y_var)
    req(length(x_vars) > 0)
    df <- reg_data()
    formula_str <- paste(y_var, "~", paste(x_vars, collapse = " + "))
    lm(as.formula(formula_str), data = df, na.action = na.omit)
  })

  # Regression Summary
  output$reg_summary_ui <- renderUI({
    req(input$reg_y, input$reg_x)
    model <- reg_model()
    s <- summary(model)
    is_id <- identical(input$selected_lang, "id")

    if (is_id) {
      tags$div(class = "interp-box",
        tags$div(class = "interp-title", "\U0001F4D0 Model: Regresi Linier OLS"),
        tags$p(
          tags$b("Formula: "), paste(input$reg_y, "~", paste(input$reg_x, collapse = " + "))
        ),
        tags$p(
          tags$b("R\u00B2: "), sprintf("%.4f", s$r.squared),
          " | ",
          tags$b("R\u00B2 Disesuaikan: "), sprintf("%.4f", s$adj.r.squared)
        ),
        tags$p(
          tags$b("F-statistik: "), sprintf("%.2f", s$fstatistic[1]),
          " (df1=", s$fstatistic[2], ", df2=", s$fstatistic[3], ")",
          " | ",
          tags$b("p-value: "),
          tags$span(
            style = if (pf(s$fstatistic[1], s$fstatistic[2], s$fstatistic[3], lower.tail = FALSE) < 0.05)
                      "color: #2a9d8f; font-weight:700;" else "color: #f43f5e; font-weight:700;",
            sprintf("%.6f", pf(s$fstatistic[1], s$fstatistic[2], s$fstatistic[3], lower.tail = FALSE))
          )
        ),
        tags$p(
          tags$b("Standar Error Residual: "), sprintf("%.4f", s$sigma),
          " | ",
          tags$b("Observasi: "), nrow(model$model)
        ),
        tags$p(style = "color: #7b68a0; font-size: 12px; margin-top: 8px;",
          if (s$r.squared >= 0.7) "\u2705 Kecocokan model sangat kuat \u2014 variabel independen menjelaskan porsi besar varians."
          else if (s$r.squared >= 0.4) "\U0001F4CA Kecocokan model moderat \u2014 pertimbangkan menambah variabel penjelas lainnya."
          else "\u26A0\uFE0F Kecocokan model lemah \u2014 variabel yang dipilih mungkin bukan prediktor kuat."
        )
      )
    } else {
      tags$div(class = "interp-box",
        tags$div(class = "interp-title", "\U0001F4D0 Model: OLS Linear Regression"),
        tags$p(
          tags$b("Formula: "), paste(input$reg_y, "~", paste(input$reg_x, collapse = " + "))
        ),
        tags$p(
          tags$b("R\u00B2: "), sprintf("%.4f", s$r.squared),
          " | ",
          tags$b("Adjusted R\u00B2: "), sprintf("%.4f", s$adj.r.squared)
        ),
        tags$p(
          tags$b("F-statistic: "), sprintf("%.2f", s$fstatistic[1]),
          " (df1=", s$fstatistic[2], ", df2=", s$fstatistic[3], ")",
          " | ",
          tags$b("p-value: "),
          tags$span(
            style = if (pf(s$fstatistic[1], s$fstatistic[2], s$fstatistic[3], lower.tail = FALSE) < 0.05)
                      "color: #2a9d8f; font-weight:700;" else "color: #f43f5e; font-weight:700;",
            sprintf("%.6f", pf(s$fstatistic[1], s$fstatistic[2], s$fstatistic[3], lower.tail = FALSE))
          )
        ),
        tags$p(
          tags$b("Residual Std. Error: "), sprintf("%.4f", s$sigma),
          " | ",
          tags$b("Observations: "), nrow(model$model)
        ),
        tags$p(style = "color: #7b68a0; font-size: 12px; margin-top: 8px;",
          if (s$r.squared >= 0.7) "\u2705 Strong model fit \u2014 the independent variables explain a large portion of the variance."
          else if (s$r.squared >= 0.4) "\U0001F4CA Moderate model fit \u2014 consider adding more explanatory variables."
          else "\u26A0\uFE0F Weak model fit \u2014 the selected variables may not be strong predictors."
        )
      )
    }
  })

  # Coefficient Table
  output$dt_reg_coef <- renderDT({
    model <- reg_model()
    s <- summary(model)
    lang <- if (is.null(input$selected_lang)) "en" else input$selected_lang
    is_id <- identical(lang, "id")
    coef_df <- as.data.frame(s$coefficients)
    coef_df$Variable <- rownames(coef_df)
    coef_df$Variable <- sapply(coef_df$Variable, function(v) {
      if (v == "(Intercept)") return(if (is_id) "(Konstanta Intersep)" else "(Intercept)")
      col_labels(v, lang)
    })
    coef_df <- coef_df[, c("Variable", "Estimate", "Std. Error", "t value", "Pr(>|t|)")]
    
    col_var  <- if (is_id) "Variabel" else "Variable"
    col_est  <- if (is_id) "Estimasi" else "Estimate"
    col_se   <- if (is_id) "Standar Error" else "Std. Error"
    col_t    <- if (is_id) "t-statistik" else "t-value"
    col_p    <- if (is_id) "p-value" else "p-value"
    col_sig  <- if (is_id) "Signifikansi" else "Significance"
    
    names(coef_df) <- c(col_var, col_est, col_se, col_t, col_p)
    coef_df[[col_sig]] <- ifelse(coef_df[[col_p]] < 0.001, "***",
                          ifelse(coef_df[[col_p]] < 0.01, "**",
                          ifelse(coef_df[[col_p]] < 0.05, "*",
                          ifelse(coef_df[[col_p]] < 0.1, ".", ""))))
    coef_df[[col_est]] <- round(coef_df[[col_est]], 4)
    coef_df[[col_se]]  <- round(coef_df[[col_se]], 4)
    coef_df[[col_t]]   <- round(coef_df[[col_t]], 3)
    coef_df[[col_p]]   <- round(coef_df[[col_p]], 6)

    datatable(coef_df,
      options = list(dom = "t", pageLength = 20, scrollX = TRUE,
                     language = dt_lang_opt(is_id)),
      rownames = FALSE,
      class = "stripe hover compact"
    ) %>%
      formatStyle(col_est,
        color = styleInterval(0, c(clr_coral, clr_teal)),
        fontWeight = "bold"
      ) %>%
      formatStyle(col_sig,
        color = styleEqual(c("***", "**", "*", ".", ""),
                           c("#15483e", "#2a9d8f", "#7ec8b8", "#f2c97a", "#ccc")),
        fontWeight = "bold"
      )
  })

  # Scatter Plot with Regression Line (first X variable)
  output$plot_regression_scatter <- renderPlotly({
    req(input$reg_y, input$reg_x)
    lang <- if (is.null(input$selected_lang)) "en" else input$selected_lang
    is_id <- identical(lang, "id")
    df <- reg_data()
    x_var <- input$reg_x[1]

    # Simple regression for the scatter
    model_simple <- lm(as.formula(paste(input$reg_y, "~", x_var)), data = df, na.action = na.omit)
    df_clean <- na.omit(df[, c(x_var, input$reg_y)])
    x_seq <- seq(min(df_clean[[x_var]]), max(df_clean[[x_var]]), length.out = 100)
    y_pred <- predict(model_simple, newdata = setNames(data.frame(x_seq), x_var))

    fig <- plot_ly() %>%
      add_trace(
        x = df_clean[[x_var]],
        y = df_clean[[input$reg_y]],
        type = "scatter", mode = "markers",
        marker = list(color = clr_azure, size = 9, opacity = 0.75,
                      line = list(color = "#fff", width = 1)),
        name = if (is_id) "Observasi" else "Observations",
        hovertemplate = paste0(
          col_labels(x_var, lang), ": %{x:.2f}<br>",
          col_labels(input$reg_y, lang), ": %{y:.2f}<extra></extra>"
        )
      ) %>%
      add_trace(
        x = x_seq, y = y_pred,
        type = "scatter", mode = "lines",
        line = list(color = clr_navy, width = 2.5),
        name = if (is_id) "Garis Regresi" else "Regression Line",
        hovertemplate = if (is_id) "Prediksi: %{y:.2f}<extra></extra>" else "Predicted: %{y:.2f}<extra></extra>"
      ) %>%
      layout(
        title = list(
          text = paste0(col_labels(input$reg_y, lang), " vs ", col_labels(x_var, lang)),
          font = list(size = 13, color = clr_navy)
        ),
        xaxis = list(title = col_labels(x_var, lang)),
        yaxis = list(title = col_labels(input$reg_y, lang)),
        legend = list(orientation = "h", y = -0.18, x = 0.5, xanchor = "center"),
        plot_bgcolor = "rgba(0,0,0,0)",
        paper_bgcolor = "rgba(0,0,0,0)",
        font = list(family = "Segoe UI, Arial"),
        margin = list(t = 45, b = 60)
      )
    fig %>% config(responsive = TRUE, displaylogo = FALSE, displayModeBar = FALSE)
  })

  # Residual Diagnostics
  output$plot_residuals <- renderPlotly({
    req(input$reg_y, input$reg_x)
    lang <- if (is.null(input$selected_lang)) "en" else input$selected_lang
    is_id <- identical(lang, "id")
    model <- reg_model()
    residuals_val <- residuals(model)
    fitted_val <- fitted(model)

    fig <- plot_ly() %>%
      add_trace(
        x = fitted_val, y = residuals_val,
        type = "scatter", mode = "markers",
        marker = list(color = clr_rose, size = 8, opacity = 0.7,
                      line = list(color = "#fff", width = 1)),
        name = if (is_id) "Residual" else "Residuals",
        hovertemplate = if (is_id) "Prediksi: %{x:.2f}<br>Residual: %{y:.2f}<extra></extra>" else "Fitted: %{x:.2f}<br>Residual: %{y:.2f}<extra></extra>"
      ) %>%
      layout(
        title = list(
          text = if (is_id) "Residual vs Nilai Prediksi (Fitted)" else "Residuals vs Fitted Values",
          font = list(size = 13, color = clr_navy)
        ),
        xaxis = list(title = if (is_id) "Nilai Prediksi (Fitted Values)" else "Fitted Values"),
        yaxis = list(title = if (is_id) "Residual" else "Residuals"),
        shapes = list(list(type = "line", x0 = min(fitted_val), x1 = max(fitted_val),
                           y0 = 0, y1 = 0,
                           line = list(color = clr_navy, width = 1.5, dash = "dash"))),
        plot_bgcolor = "rgba(0,0,0,0)",
        paper_bgcolor = "rgba(0,0,0,0)",
        font = list(family = "Segoe UI, Arial"),
        margin = list(t = 45)
      )
    fig %>% config(responsive = TRUE, displaylogo = FALSE, displayModeBar = FALSE)
  })

  # Correlation Matrix with Horizontal Clean Labels
  output$plot_corr_matrix <- renderPlotly({
    req(input$reg_y, input$reg_x)
    lang <- if (is.null(input$selected_lang)) "en" else input$selected_lang
    is_id <- identical(lang, "id")
    df <- reg_data()
    vars <- c(input$reg_y, input$reg_x)
    vars <- vars[vars %in% names(df)]
    df_sub <- df[, vars, drop = FALSE]
    df_sub <- na.omit(df_sub)

    if (ncol(df_sub) < 2) return(plotly_empty())

    corr_mat <- cor(df_sub, use = "complete.obs")
    raw_labels <- sapply(colnames(corr_mat), function(x) col_labels(x, lang))

    # Clean wrap function for horizontal labels
    wrap_label <- function(lbl, max_chars = 16) {
      words <- strsplit(lbl, " ")[[1]]
      if (length(words) <= 1) return(lbl)
      res <- ""
      cur_line <- ""
      for (w in words) {
        if (nchar(cur_line) + nchar(w) + 1 > max_chars) {
          res <- if (res == "") cur_line else paste0(res, "<br>", cur_line)
          cur_line <- w
        } else {
          cur_line <- if (cur_line == "") w else paste(cur_line, w)
        }
      }
      if (cur_line != "") res <- if (res == "") cur_line else paste0(res, "<br>", cur_line)
      res
    }
    wrapped_labels <- sapply(raw_labels, wrap_label)

    fig <- plot_ly(
      x = wrapped_labels,
      y = wrapped_labels,
      z = round(corr_mat, 3),
      type = "heatmap",
      colorscale = list(c(0, clr_rose), c(0.5, "#ffffff"), c(1, clr_emerald)),
      zmin = -1, zmax = 1,
      text = round(corr_mat, 3),
      hovertemplate = "%{x} vs %{y}<br>r = %{z:.3f}<extra></extra>"
    ) %>%
      layout(
        title = list(
          text = if (is_id) "Matriks Korelasi Variabel Terpilih" else "Correlation Matrix of Selected Variables",
          font = list(size = 14, color = clr_navy)
        ),
        xaxis = list(tickfont = list(size = 9.5), tickangle = 0),
        yaxis = list(tickfont = list(size = 9.5)),
        plot_bgcolor = "rgba(0,0,0,0)",
        paper_bgcolor = "rgba(0,0,0,0)",
        font = list(family = "Segoe UI, Arial"),
        margin = list(t = 55, l = 135, b = 90)
      )
    fig %>% config(responsive = TRUE, displaylogo = FALSE, displayModeBar = FALSE)
  })

  # ---------------------------------------------------------------------------
  # TAB 7: BUSINESS OPPORTUNITIES (NEW)
  # ---------------------------------------------------------------------------

  # Profitability Gap Chart
  output$plot_biz_profitability <- renderPlotly({
    df <- df_pendapatan_react()
    is_id <- identical(input$selected_lang, "id")
    occ_days <- if (is.null(input$slider_hari_occ)) 10 else input$slider_hari_occ
    max_y <- max(c(df$pendapatan_airbnb, df$sewa_jk_panjang), na.rm = TRUE)

    fig <- plot_ly(df, x = ~kota, type = "bar",
      name = if (is_id) paste0("Pendapatan Airbnb (", occ_days, " hari)") else paste0("Airbnb Revenue (", occ_days, " days)"),
      y    = ~pendapatan_airbnb,
      marker = list(color = clr_coral, opacity = 0.9),
      text = ~paste0("\u20AC", format(round(pendapatan_airbnb), big.mark = ",")),
      textposition = "outside",
      hovertemplate = if (is_id) "<b>%{x}</b><br>Airbnb: \u20AC%{y:,.0f}<extra></extra>" else "<b>%{x}</b><br>Airbnb: \u20AC%{y:,.0f}<extra></extra>"
    ) %>%
      add_trace(
        name = if (is_id) "Sewa Jangka Panjang" else "Long-Term Rent",
        y    = ~sewa_jk_panjang,
        marker = list(color = clr_teal, opacity = 0.85),
        text = ~paste0("\u20AC", format(round(sewa_jk_panjang), big.mark = ",")),
        textposition = "outside",
        hovertemplate = if (is_id) "<b>%{x}</b><br>Sewa: \u20AC%{y:,.0f}<extra></extra>" else "<b>%{x}</b><br>Rent: \u20AC%{y:,.0f}<extra></extra>"
      ) %>%
      layout(
        barmode = "group",
        title = list(
          text = if (is_id) "Kesenjangan Pendapatan: Airbnb vs Sewa Jangka Panjang" else "Revenue Gap: Airbnb vs Long-Term Rent by City",
          font = list(size = 13, color = clr_navy)
        ),
        xaxis = list(title = if (is_id) "Kota" else "City"),
        yaxis = list(title = if (is_id) "EUR / Bulan" else "EUR / Month", tickprefix = "\u20AC", range = c(0, max_y * 1.18)),
        legend = list(orientation = "h", y = -0.22, x = 0.5, xanchor = "center"),
        plot_bgcolor = "rgba(0,0,0,0)",
        paper_bgcolor = "rgba(0,0,0,0)",
        font = list(family = "Segoe UI, Arial"),
        margin = list(t = 45, b = 65)
      )
    fig %>% config(responsive = TRUE, displaylogo = FALSE, displayModeBar = FALSE)
  })

  # Vulnerability vs Profitability
  output$plot_biz_vulnerability <- renderPlotly({
    is_id <- identical(input$selected_lang, "id")
    t_tract <- if (is_id) "Sektor: " else "Tract: "
    t_prof  <- if (is_id) "Profitabilitas: " else "Profitability: "
    t_unemp <- if (is_id) "Pengangguran: " else "Unemployment: "
    t_popev <- if (is_id) "Evolusi Populasi: " else "Pop. Evolution: "

    fig <- plot_ly(df09,
      x = ~profitabilitas_sewa_wisata_vs_tradisional_persen,
      y = ~tingkat_pengangguran_persen,
      type = "scatter", mode = "markers",
      size = ~kepadatan_hunian_wisata_persen,
      sizes = c(8, 50),
      color = ~evolusi_populasi_2015_2018_persen,
      colors = c(clr_rose, clr_butter, clr_emerald),
      marker = list(opacity = 0.8, line = list(color = "#fff", width = 1)),
      text = ~paste0(
        t_tract, census_tract,
        "<br>", t_prof, profitabilitas_sewa_wisata_vs_tradisional_persen, "%",
        "<br>", t_unemp, tingkat_pengangguran_persen, "%",
        "<br>", t_popev, evolusi_populasi_2015_2018_persen, "%"
      ),
      hovertemplate = "%{text}<extra></extra>"
    ) %>%
      layout(
        title = list(
          text = if (is_id) "Profitabilitas Sewa Wisata vs Pengangguran (51 Sektor Seville)" else "Tourism Profitability vs Unemployment (Seville Tracts)",
          font = list(size = 13, color = clr_navy)
        ),
        xaxis = list(title = if (is_id) "Profitabilitas Sewa Wisata (%)" else "Tourism Rental Profitability (%)", ticksuffix = "%"),
        yaxis = list(title = if (is_id) "Tingkat Pengangguran (%)" else "Unemployment Rate (%)", ticksuffix = "%"),
        coloraxis = list(colorbar = list(title = if (is_id) "Evolusi Pop. (%)" else "Pop. Evol. (%)")),
        plot_bgcolor = "rgba(0,0,0,0)",
        paper_bgcolor = "rgba(0,0,0,0)",
        font = list(family = "Segoe UI, Arial"),
        margin = list(t = 45)
      )
    fig %>% config(responsive = TRUE, displaylogo = FALSE, displayModeBar = FALSE)
  })
}

# =============================================================================
# RUN
# =============================================================================
shinyApp(ui = ui, server = server)
