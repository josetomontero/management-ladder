## 13_build_SAUeez.R: SAU panels "by area" = catch INSIDE the EEZ (Sea Around Us, spatial allocation).
## Data: public API of Sea Around Us (api.seaaroundus.org/api/v1/eez/tonnage/<dim>/?region_id=<id>), downloaded to
## data_SAU_EEZ/raw/<id>_<dim>.json (dims: country = fishing country; catchtype; reporting-status).
## Outputs (results/inputs/):
##   panel_SAUeez.csv     catch (landings) of ALL fleets inside the EEZs of the sovereign country / EEZ area
##   panel_SAUeezDom.csv  catch of the OWN fleet inside its EEZs / EEZ area
##   externalization_SAU.csv  by country-year: territorial, own in EEZ, foreign in EEZ, total fleet (SAU by fleet), outside own EEZ
## Same denominator (sovereign eez_km2), same GDP and window as the other series.
args <- commandArgs(FALSE); sd <- dirname(sub("--file=","",args[grep("--file=",args)])); if(length(sd)==0||sd=="") sd<-"."
source(file.path(sd,"00_config.R"))
suppressPackageStartupMessages({library(dplyr); library(jsonlite); library(countrycode)})
RAW <- file.path(OUT, "data_SAU_EEZ", "raw")
eez <- fromJSON(file.path(OUT, "data_SAU_EEZ", "eez_list.json"))$data
cov <- read.csv(file.path(DIR_IN, "covariates_gdp_wgi_eez.csv"))
sov_ok <- unique(cov$iso3[!is.na(cov$eez_km2)])

## ---- SAU name -> ISO3 of the sovereign state (territories to the sovereign, as in the EEZ denominator by ISO_SOV1)
fix <- c("Micronesia (Federated States of)" = "FSM", "US Virgin Isl." = "USA", "Korea (South)" = "KOR", "Korea (North)" = "PRK", "Micronesia" = "FSM", "Congo (ex-Zaire)" = "COD", "Congo, R. of" = "COG", "Congo (Brazzaville)" = "COG",
         "Saint Martin" = "FRA", "St Martin" = "FRA", "Sint Maarten" = "NLD", "Curaçao" = "NLD", "Curacao" = "NLD", "Bonaire" = "NLD", "Saba and Sint Eustatius" = "NLD",
         "South Cyprus" = "CYP", "North Cyprus" = "CYP", "Cyprus (South)" = "CYP", "Cyprus (North)" = "CYP", "Gaza Strip" = "PSE", "Türkiye" = "TUR",
         "Timor Leste" = "TLS", "Channel Isl." = "GBR", "Kosovo" = NA, "Unknown Fishing Country" = NA, "Fishing country unknown" = NA, "Others" = NA)
terr2sov <- c(GRL = "DNK", FRO = "DNK", PRI = "USA", GUM = "USA", VIR = "USA", ASM = "USA", MNP = "USA", UMI = "USA", NCL = "FRA", PYF = "FRA", GUF = "FRA", GLP = "FRA",
              MTQ = "FRA", REU = "FRA", MYT = "FRA", SPM = "FRA", WLF = "FRA", ATF = "FRA", BLM = "FRA", MAF = "FRA", HKG = "CHN", MAC = "CHN", BMU = "GBR", CYM = "GBR",
              VGB = "GBR", TCA = "GBR", AIA = "GBR", MSR = "GBR", FLK = "GBR", SGS = "GBR", SHN = "GBR", PCN = "GBR", IOT = "GBR", GIB = "GBR", JEY = "GBR", GGY = "GBR", IMN = "GBR",
              ABW = "NLD", CUW = "NLD", SXM = "NLD", BES = "NLD", ANT = "NLD", COK = "NZL", NIU = "NZL", TKL = "NZL", CXR = "AUS", CCK = "AUS", NFK = "AUS", HMD = "AUS",
              SJM = "NOR", BVT = "NOR", ESH = "MAR", ALA = "FIN")
to_iso <- function(nm){ u <- unique(nm); m <- to_iso_u(u); unname(m[match(nm, u)]) }
to_iso_u <- function(nm){
  out <- rep(NA_character_, length(nm))
  for(i in seq_along(nm)){
    x <- nm[i]; if(x %in% names(fix)){ out[i] <- fix[[x]]; next }
    main <- trimws(sub("\\s*\\(.*$", "", x)); par <- ifelse(grepl("\\(", x), sub("^.*\\((.*)\\).*$", "\\1", x), NA)
    par <- gsub("^UK$", "United Kingdom", par); par <- gsub("^USA$", "United States", par)
    ip <- if(!is.na(par)) suppressWarnings(countrycode(par, "country.name", "iso3c", warn = FALSE)) else NA
    im <- suppressWarnings(countrycode(main, "country.name", "iso3c", warn = FALSE))
    out[i] <- if(!is.na(ip)) ip else im }
  ifelse(out %in% names(terr2sov), terr2sov[out], out) }
eez$iso3 <- to_iso(eez$title)
cat("EEZ without sovereign ISO3:", paste(eez$title[is.na(eez$iso3)], collapse = "; "), "\n")
cat("EEZ with a sovereign without EEZ area in the panel:", paste(unique(eez$title[!is.na(eez$iso3) & !(eez$iso3 %in% sov_ok)]), collapse = "; "), "\n")
write.csv(eez, file.path(OUT, "data_SAU_EEZ", "eez_to_sovereign.csv"), row.names = FALSE)

rd <- function(id, dim){ f <- file.path(RAW, paste0(id, "_", dim, ".json")); if(!file.exists(f)) return(NULL)
  j <- tryCatch(fromJSON(f, simplifyVector = FALSE)$data, error = function(e) NULL); if(is.null(j) || length(j) == 0) return(NULL)
  bind_rows(lapply(j, function(s){ v <- s$values; data.frame(key = s$key, year = sapply(v, function(z) z[[1]]), t = sapply(v, function(z) if(is.null(z[[2]])) 0 else z[[2]])) })) }
L <- list(); miss <- c()
for(k in seq_len(nrow(eez))){ id <- eez$id[k]
  cc <- rd(id, "country"); ct <- rd(id, "catchtype"); if(is.null(cc) || is.null(ct)){ miss <- c(miss, eez$title[k]); next }
  sh <- ct %>% group_by(year) %>% summarise(tot = sum(t), land = sum(t[key == "Landings"]), .groups = "drop") %>% mutate(land_share = ifelse(tot > 0, land/tot, NA))
  cc$fish_iso <- to_iso(cc$key)
  L[[length(L) + 1]] <- cc %>% left_join(sh[, c("year","land_share")], by = "year") %>% mutate(eez_id = id, eez_title = eez$title[k], iso3 = eez$iso3[k], land = t * land_share) }
D <- bind_rows(L); cat("EEZ without data:", paste(miss, collapse = "; "), "\n")
cat("Fishing entities without ISO3 (total tonnes):\n"); print(D %>% filter(is.na(fish_iso)) %>% group_by(key) %>% summarise(Mt = sum(t)/1e6) %>% arrange(-Mt) %>% head(12))
D <- D %>% filter(!is.na(iso3), year >= YEAR_MIN, year <= YEAR_MAX)
## landings of each fleet by destination EEZ (sovereign state), to break down the catch taken outside the own EEZ (script 23)
write.csv(D %>% filter(!is.na(fish_iso)) %>% group_by(fish_iso, eez_iso = iso3, year) %>% summarise(land = sum(land, na.rm = TRUE), .groups = "drop"),
          file.path(DIR_IN, "SAU_fleet_by_EEZ.csv"), row.names = FALSE)
agg <- D %>% mutate(dom = !is.na(fish_iso) & fish_iso == iso3) %>% group_by(iso3, year) %>%
  summarise(terr_land = sum(land, na.rm = TRUE), dom_land = sum(land[dom], na.rm = TRUE), terr_catch = sum(t), dom_catch = sum(t[dom]), .groups = "drop") %>%
  mutate(foreign_land = terr_land - dom_land)
mk <- function(col) cov %>% filter(year >= YEAR_MIN, year <= YEAR_MAX) %>% left_join(agg[, c("iso3","year",col)] %>% rename(landings_t = !!col), by = c("iso3","year")) %>%
  mutate(intensity = landings_t/eez_km2)
write.csv(mk("terr_land"), file.path(DIR_IN, "panel_SAUeez.csv"), row.names = FALSE)
write.csv(mk("dom_land"),  file.path(DIR_IN, "panel_SAUeezDom.csv"), row.names = FALSE)
## externalization: total fleet (SAU by fleet, landings) vs own catch inside the own EEZ
fl <- read.csv(file.path(DIR_IN, "panel_SAU.csv")) %>% select(iso3, year, fleet_land = landings_t)
fa <- read.csv(file.path(DIR_IN, "panel_FAOmar.csv")) %>% select(iso3, year, fao_land = landings_t)
ext <- agg %>% full_join(fl, by = c("iso3","year")) %>% full_join(fa, by = c("iso3","year")) %>%
  mutate(outside_land = pmax(fleet_land - dom_land, 0), share_outside = ifelse(fleet_land > 0, outside_land/fleet_land, NA), share_foreign_in_eez = ifelse(terr_land > 0, foreign_land/terr_land, NA))
write.csv(ext, file.path(DIR_IN, "externalization_SAU.csv"), row.names = FALSE)
cat("Countries with territorial catch:", n_distinct(agg$iso3), "| territorial tonnes 1950-2019 (landings):", signif(sum(agg$terr_land), 4),
    "| own fleet in own EEZ:", signif(sum(agg$dom_land), 4), "| total fleet SAU:", signif(sum(fl$fleet_land, na.rm = TRUE), 4), "\n")
chk <- ext %>% filter(iso3 %in% c("CHL","ESP","JPN","KOR","PER","MRT","NOR","CHN"), year %in% c(1970, 2000, 2015)) %>% mutate(across(where(is.numeric) & !year, ~signif(.x, 3)))
print(as.data.frame(chk[, c("iso3","year","terr_land","dom_land","foreign_land","fleet_land","fao_land","share_outside","share_foreign_in_eez")]))
