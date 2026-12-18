## 01: builds country-year panels FAO / FAOterr / SAU with IDENTICAL denominator (sovereign EEZ),
## IDENTICAL GDPpc PPP (gdp_pc_ppp_best) and WGI PC1, window 1950-2019; documents coverage.
args <- commandArgs(FALSE); sd <- dirname(sub("--file=","",args[grep("--file=",args)])); if(length(sd)==0||sd=="") sd<-"."
source(file.path(sd,"00_config.R"))
suppressMessages({library(dplyr);library(data.table);library(countrycode)})
cols <- c("iso3","year","eez_km2","gdp_pc_ppp_best","PC1","wgi_mean6")
tx <- unique(as.data.frame(fread(P_MASTER_TXT, select = cols)))
cov <- tx
if (file.exists(P_RDATA_V2)) {   # adds country-year rows from the SAU object (years with SAU but without FAO)
  e <- new.env(); load(P_RDATA_V2, envir = e)
  m2 <- unique(as.data.frame(e$master_all_data)[, intersect(cols, names(e$master_all_data))]); rm(e); gc()
  key <- function(d) paste(d$iso3, d$year)
  ov <- merge(tx, m2, by = c("iso3","year"), suffixes = c(".t",".s"))
  cat("Overlap txt vs SAU object:", nrow(ov), "rows; gdp equal:", mean(abs(ov$gdp_pc_ppp_best.t - ov$gdp_pc_ppp_best.s) < 1e-6, na.rm = TRUE),
      "; eez equal:", mean(abs(ov$eez_km2.t - ov$eez_km2.s) < 1e-6, na.rm = TRUE), "\n")
  add <- m2[!(key(m2) %in% key(tx)), ]; cov <- bind_rows(tx, add)
}
cov <- cov %>% filter(year >= YEAR_MIN, year <= YEAR_MAX) %>% distinct(iso3, year, .keep_all = TRUE)
eez <- cov %>% filter(!is.na(eez_km2)) %>% group_by(iso3) %>% summarise(eez_km2 = first(eez_km2), .groups = "drop")
cov <- cov %>% select(-eez_km2) %>% left_join(eez, by = "iso3")
write.csv(cov, file.path(DIR_IN, "covariates_gdp_wgi_eez.csv"), row.names = FALSE)

## ---- FAO FishStat 2025 (Q_tlw), UN code -> ISO3
cg <- fread(P_FAO_CTRY, select = c("UN_Code","ISO3_Code","Name_En")); cg[, code := as.integer(UN_Code)]
fr <- fread(P_FAO_CSV); setnames(fr, c("code","species","area","measure","year","value","status"))
fr <- fr[measure == "Q_tlw"]; fr[, code := as.integer(code)]
cat("Fraction of FAO tonnes in inland waters (areas 1-7):", fr[area <= 7 & year %between% c(YEAR_MIN, YEAR_MAX), sum(value)]/fr[year %between% c(YEAR_MIN, YEAR_MAX), sum(value)], "\n")
mk_fao <- function(dt){ x <- dt[, .(landings_t = sum(value, na.rm = TRUE)), by = .(code, year)]; x <- merge(x, unique(cg[, .(code, iso3_fao = ISO3_Code, name = Name_En)]), by = "code", all.x = TRUE); x <- as.data.frame(x); x %>% filter(!is.na(iso3_fao), iso3_fao != "") %>% transmute(iso3 = iso3_fao, year = as.integer(year), landings_t) %>% group_by(iso3, year) %>% summarise(landings_t = sum(landings_t), .groups = "drop") }
fao_mar <- mk_fao(fr[area >= 18])   # FAO marine areas only (18-88)
fao_raw <- fr[, .(landings_t = sum(value, na.rm = TRUE)), by = .(code, year)]
fao_raw <- merge(fao_raw, unique(cg[, .(code, iso3_fao = ISO3_Code, name = Name_En)]), by = "code", all.x = TRUE)
unm <- fao_raw[is.na(iso3_fao) | iso3_fao == "", .(t_total = sum(landings_t)), by = .(code)]
cat("FAO codes without ISO3:", nrow(unm), "; tonnes:", sum(unm$t_total), "\n")
fao_raw <- as.data.frame(fao_raw)
terr <- list(FRA=c("PYF","NCL","WLF","REU","GLP","MTQ","GUF","MYT","SPM","BLM","MAF"), DNK=c("GRL","FRO"),
  USA=c("GUM","PRI","VIR","ASM","MNP","UMI"), GBR=c("FLK","SHN","BMU","CYM","VGB","AIA","MSR","TCA","GIB","IOT","PCN","GGY","JEY","IMN"),
  NLD=c("ABW","CUW","SXM","BES"), NZL=c("COK","NIU","TKL"), AUS=c("CCK","CXR","NFK","HMD"), CHN=c("HKG","MAC"))
tmap <- setNames(rep(names(terr), lengths(terr)), unlist(terr))
fao <- fao_raw %>% filter(!is.na(iso3_fao), iso3_fao != "") %>% transmute(iso3 = iso3_fao, year = as.integer(year), landings_t) %>% group_by(iso3, year) %>% summarise(landings_t = sum(landings_t), .groups = "drop")
fao_terr <- fao %>% mutate(iso3 = ifelse(iso3 %in% names(tmap), unname(tmap[iso3]), iso3)) %>% group_by(iso3, year) %>% summarise(landings_t = sum(landings_t), .groups = "drop")

## ---- SAU: landings Reported+Unreported (without discards), fishing_entity -> sovereign iso3
sau <- fread(P_SAU_CSV); sau <- as.data.frame(sau)
fix <- c("Aruba (Netherlands)"="NLD","Ascension Isl. (UK)"="GBR","Brit. Indian Ocean Terr. (UK)"="GBR","Channel Isl. (UK)"="GBR",
 "Christmas Isl. (Australia)"="AUS","Cocos (Keeling) Isl. (Australia)"="AUS","Faeroe Isl. (Denmark)"="DNK","Guadeloupe (France)"="FRA",
 "Guam (USA)"="USA","Mayotte (France)"="FRA","Micronesia"="FSM","New Caledonia (France)"="FRA","Niue (New Zealand)"="NZL",
 "Norfolk Isl. (Australia)"="AUS","North Marianas (USA)"="USA","Puerto Rico (USA)"="USA","Réunion (France)"="FRA",
 "Saint Pierre & Miquelon (France)"="FRA","St Barthelemy (France)"="FRA","St Martin"="FRA","Tokelau (New Zealand)"="NZL",
 "Tristan da Cunha Isl. (UK)"="GBR","US Virgin Isl."="USA","Wallis & Futuna Isl. (France)"="FRA","Unknown Fishing Country"=NA_character_)
sau <- sau %>% mutate(fe = trimws(gsub("\\s+"," ",fishing_entity)), catch_type = tools::toTitleCase(tolower(trimws(catch_type))),
  reporting_status = tools::toTitleCase(tolower(trimws(reporting_status))), tonnes = suppressWarnings(as.numeric(tonnes)))
ents <- unique(sau$fe); mp <- ifelse(ents %in% names(fix), unname(fix[ents]), countrycode(ents, "country.name", "iso3c", warn = FALSE)); names(mp) <- ents
sau$iso3 <- unname(mp[sau$fe])
unm_sau <- sau %>% filter(is.na(iso3)) %>% group_by(fe) %>% summarise(t = sum(tonnes, na.rm = TRUE), .groups = "drop") %>% arrange(-t)
write.csv(unm_sau, file.path(DIR_IN, "coverage_SAU_entities_without_iso3.csv"), row.names = FALSE)
sau_cy <- sau %>% filter(!is.na(iso3), !is.na(tonnes), catch_type == "Landings", reporting_status %in% c("Reported","Unreported")) %>%
  group_by(iso3, year) %>% summarise(landings_t = sum(tonnes), .groups = "drop")

mk <- function(land) cov %>% left_join(land %>% filter(year >= YEAR_MIN, year <= YEAR_MAX), by = c("iso3","year")) %>%
  mutate(intensity = landings_t / eez_km2)
P <- list(FAO = mk(fao), FAOterr = mk(fao_terr), FAOmar = mk(fao_mar), SAU = mk(sau_cy))
for (s in names(P)) write.csv(P[[s]], file.path(DIR_IN, paste0("panel_", s, ".csv")), row.names = FALSE)

## ---- Coverage
cmp <- full_join(P$FAO %>% select(iso3, year, fao = landings_t), P$SAU %>% select(iso3, year, sau = landings_t), by = c("iso3","year"))
cat("Ratio SAU/FAO (both >0): median", median(cmp$sau/cmp$fao, na.rm = TRUE), "\n")
cover <- bind_rows(lapply(names(P), function(s){ d <- P[[s]]; ok <- d %>% filter(!is.na(landings_t), landings_t > 0, !is.na(eez_km2), !is.na(gdp_pc_ppp_best))
 data.frame(series = s, countries_with_eez = n_distinct(d$iso3[!is.na(d$eez_km2)]), countries_with_catch_pos_gdp_eez = n_distinct(ok$iso3),
  usable_country_year_rows = nrow(ok), rows_with_zero_and_gdp = sum(d$landings_t == 0 & !is.na(d$gdp_pc_ppp_best), na.rm = TRUE),
  total_tonnes_1950_2019 = sum(d$landings_t, na.rm = TRUE)) }))
write.csv(cover, file.path(DIR_RES, "coverage_summary.csv"), row.names = FALSE); print(cover)
## catch left out because it has no own sovereign EEZ (territories) or no GDP
lost <- function(land, nm){ land %>% filter(year >= YEAR_MIN, year <= YEAR_MAX) %>% left_join(eez, by = "iso3") %>% filter(is.na(eez_km2)) %>%
  group_by(iso3) %>% summarise(t_total = sum(landings_t), years = n(), .groups = "drop") %>% arrange(-t_total) %>% mutate(series = nm) }
L <- bind_rows(lost(fao, "FAO"), lost(sau_cy, "SAU")); write.csv(L, file.path(DIR_RES, "coverage_catch_without_EEZ.csv"), row.names = FALSE)
print(head(L %>% filter(series == "FAO"), 8)); print(head(L %>% filter(series == "SAU"), 8))
sets <- lapply(P, function(d) unique(d$iso3[!is.na(d$landings_t) & d$landings_t > 0 & !is.na(d$gdp_pc_ppp_best) & !is.na(d$eez_km2)]))
cat("Countries FAO only:", setdiff(sets$FAO, sets$SAU), "\nCountries SAU only:", setdiff(sets$SAU, sets$FAO), "\n")
## groups
g_un <- read.delim(P_UNCTAD); g_g77 <- read.delim(P_G77); g_wb <- read.delim(P_WB)
grp <- data.frame(iso3 = sort(unique(cov$iso3))) %>% mutate(
  grp_UNCTAD = g_un[["Global.Group"]][match(iso3, g_un$ISO3)],
  grp_G77 = ifelse(iso3 %in% g_g77$ISO3, "Global South", "Global North"),
  grp_WB = g_wb$Global_group[match(iso3, g_wb$ISO3)])
grp$grp_G77[grp$iso3 == "SGP"] <- "Global North"   # rule of the original script (MASTER_ALL_DATA_GOBERNANCE.R)
## Europe: UNCTAD groups all of Europe with the developed economies. The classification file used (P_UNCTAD) assigns
## five European countries of the sample to the Global South; here they are assigned to the Global North (main analysis) and the
## coding of the file is kept in grp_UNCTAD_file (sensitivity analysis).
EUR5 <- c("ALB", "BIH", "MNE", "RUS", "UKR"); grp$grp_UNCTAD_file <- grp$grp_UNCTAD; grp$grp_UNCTAD[grp$iso3 %in% EUR5] <- "Global North"
write.csv(grp, file.path(DIR_IN, "groups_GN_GS.csv"), row.names = FALSE)
cat("NA UNCTAD:", sum(is.na(grp$grp_UNCTAD)), " NA WB:", sum(is.na(grp$grp_WB)), "\n")
cat("UNCTAD vs G77 differ in", sum(grp$grp_UNCTAD != grp$grp_G77, na.rm = TRUE), "; UNCTAD vs WB differ in", sum(grp$grp_UNCTAD != grp$grp_WB, na.rm = TRUE), "\n")
