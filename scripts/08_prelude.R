## 08_prelude.R: builds, from the reanalysis data, the OBJECTS that the original figure scripts expect
## (master_all_data, segmented_results_all_countries_log_income_gdppc_ppp, analyze_country_loglog, res_all/stats_tbl_all).
## Series: environment variable SRC = FAOmar (primary) | SAU. No plotting logic lives here.
args <- commandArgs(FALSE); sdp <- dirname(sub("--file=","",args[grep("--file=",args)])); if(length(sdp)==0||sdp=="") sdp<-"."
source(file.path(sdp,"00_config.R"))
SRC <- Sys.getenv("SRC", "FAOmar"); stopifnot(SRC %in% c("FAOmar","SAU","FAO","SAUeez","SAUeezDom"))
suppressPackageStartupMessages({library(dplyr);library(tibble);library(countrycode)})
OUTDIR <- file.path(DIR_FIG, switch(SRC, SAU = "original_SAU", SAUeez = "original_SAUeez", SAUeezDom = "original_SAUeezDom", "original_FAO")); dir.create(OUTDIR, FALSE, TRUE)
.res <- read.csv(file.path(DIR_RES, SRC, "country_results.csv")); .grp <- read.csv(file.path(DIR_IN, "groups_GN_GS.csv"))
.panel <- read.csv(file.path(DIR_IN, paste0("panel_", SRC, ".csv"))); .used <- read.csv(file.path(DIR_RES, SRC, "used_panel.csv"))
.nm <- function(i){ n <- countrycode(i, "iso3c", "country.name", warn = FALSE); n[i == "TWN"] <- "Taiwan"; n }
## population (WDI from 1960, PWT before) for the ratio of sums GDPpc = sum(GDPpc x pop)/sum(pop)
.pw <- read.csv(file.path(DIR_IN, "pop_pwt.csv")); .pd <- read.csv(file.path(DIR_IN, "pop_wdi.csv"))   # WDI population taken from the master table
master_all_data <- .panel %>% left_join(.pd, by = c("iso3","year")) %>% left_join(.pw, by = c("iso3","year")) %>%
  mutate(pop = ifelse(!is.na(pop_total), pop_total, pop_pwt), landings_per_eez_km2 = intensity, landings_per_eez_1000km2 = intensity * 1000, gns_Global_group = .grp$grp_UNCTAD[match(iso3, .grp$iso3)], country = .nm(iso3), wgi_mean6 = wgi_mean6) %>%
  select(iso3, year, country, gns_Global_group, eez_km2, gdp_pc_ppp_best, landings_t, landings_per_eez_km2, landings_per_eez_1000km2, pop, PC1, wgi_mean6) %>% as_tibble()
## results table with the column names of the original script (LOG_v2). EKC_support = EKC_ci, not OK -> 0 (as in the original)
segmented_results_all_countries_log_income_gdppc_ppp <- .res %>% mutate(
  country = .nm(iso3), gns_Global_group = grp_UNCTAD, gns_Income_class = NA_character_, gns_Income_group = NA_character_, gns_Region = NA_character_, income_var = "gdp_pc_ppp_best",
  years_all = ifelse(is.na(y_min), NA, paste0(YEAR_MIN, "-", YEAR_MAX)), years_used = ifelse(is.na(y_min), NA, paste0(y_min, "-", y_max)),
  slope_pre_per_log10 = slope_pre, slope_post_per_log10 = slope_post, pct_pre_per_2x = 100 * (10^delta_pre_per_2x - 1), closest_year = bp_year,
  EKC_support = ifelse(status == "OK", EKC_ci, 0L), model_status = status, wgi_mean6_near_bp = NA_real_) %>% as_tibble()
seg_results_new <- segmented_results_all_countries_log_income_gdppc_ppp
## replacement of analyze_country_loglog(): returns list(stats, per_year) from the reanalysis (same names as the original)
analyze_country_loglog <- function(ISO, min_n = 12, min_income_ratio = 1.8, ...){
  st <- seg_results_new[seg_results_new$iso3 == ISO, ]; if(nrow(st) == 0) st <- tibble(iso3 = ISO, model_status = "SKIP_insufficient_data", EKC_support = 0L, gns_Global_group = NA_character_, country = .nm(ISO))
  u <- .used[.used$iso3 == ISO, ]
  py <- tibble(iso3 = ISO, year = u$year, income = u$gdp_pc_ppp_best, landing_intensity_eez = u$intensity, log10_income = u$x, log10_intensity = u$y,
               gns_Global_group = st$gns_Global_group[1], country = st$country[1], wgi_PC1 = u$PC1)
  list(stats = st, per_year = py) }
cat("[prelude] series", SRC, "| countries", n_distinct(master_all_data$iso3), "| OK", sum(.res$status == "OK"), "| EKC_ci", sum(.res$EKC_ci == 1, na.rm = TRUE), "| output", file.path(basename(dirname(OUTDIR)), basename(OUTDIR)), "\n")
