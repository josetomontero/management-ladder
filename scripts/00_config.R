## 00_config.R: common paths and constants. All paths are relative to the repository root (the folder that contains scripts/).
## Optional environment variables:
##   ML_ROOT  repository root (by default, the parent folder of this file)
##   ML_RAW   folder with the raw data (by default, <root>/data_raw; see data_raw/README.md)
.of <- NULL; for (.f in sys.frames()) if (!is.null(.f$ofile)) .of <- .f$ofile
.cfg <- if (!is.null(.of)) dirname(normalizePath(.of)) else file.path(getwd(), "scripts")
OUT  <- Sys.getenv("ML_ROOT", unset = dirname(.cfg))
DIR_RES <- file.path(OUT, "results"); DIR_FIG <- file.path(OUT, "figures")
DIR_IN  <- file.path(DIR_RES, "inputs"); dir.create(DIR_IN, FALSE, TRUE)
RAW <- Sys.getenv("ML_RAW", unset = file.path(OUT, "data_raw"))
## The large raw files are not distributed with the repository. If they are not in RAW they are looked up in the original
## location of the project (two levels above the root: <Productos>/datos_analisis and <Productos>/datos).
.legacy <- normalizePath(file.path(OUT, "..", ".."), mustWork = FALSE)
raw <- function(name, sub = "datos_analisis"){ p <- file.path(RAW, name); if (file.exists(p)) p else file.path(.legacy, sub, name) }
BASE <- .legacy; DA <- file.path(.legacy, "datos_analisis")   # compatibility with older scripts
P_MASTER_TXT <- raw("master_all_data.txt")                                   # master country-year table (GDP, WGI, EEZ, FAO catch)
P_RDATA_V2   <- raw("R_session_Breaks_GS_GN_analisys_v2.RData")              # master_all_data object with SAU catches by fleet
P_FAO_CSV    <- raw(file.path("Capture_2025", "Capture_Quantity.csv"))       # FAO FishStat, capture production
P_FAO_CTRY   <- raw(file.path("Capture_2025", "CL_FI_COUNTRY_GROUPS.csv"))
P_SAU_CSV    <- raw(file.path("SAU_GLOBAL_1_ v50_1", "sau_global_catch_EEZ.csv"), "datos")   # Sea Around Us by fishing entity
P_TRADE      <- raw("Global_Trade_Aggregated_Quantity_English.csv")          # FAO, trade in fishery products
P_WGI        <- raw("WGI_long.txt", "datos")                                 # Worldwide Governance Indicators (long format)
P_UNCTAD <- raw("UNCTAD_GN_GS.txt"); P_G77 <- raw("GlobaSouth_G77.txt"); P_WB <- raw("global_north_south_worldbank_FY25.txt")
YEAR_MIN <- 1950L; YEAR_MAX <- 2019L
## Typeface of the figures (request of 2026-12-04: no text that looks bold): Helvetica Light instead of regular
## Helvetica. It is registered as the default family ("sans") of the ragg device, which is the one ggsave() uses
## for the PNG files. The cairo_pdf PDF files do not use this registration and keep regular Helvetica. Requires the Light
## variant of Helvetica (included in macOS). If it does not exist, the figures use the default typeface.
if (requireNamespace("systemfonts", quietly = TRUE)) try({
  if (any(systemfonts::system_fonts()$family == "Helvetica" & systemfonts::system_fonts()$style == "Light")) {
    systemfonts::register_variant("sans", "Helvetica", weight = "light"); systemfonts::register_variant("", "Helvetica", weight = "light") }
}, silent = TRUE)
