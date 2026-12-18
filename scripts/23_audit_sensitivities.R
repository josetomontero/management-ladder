## 23_audit_sensitivities.R
## Supporting tables for the sensitivity analyses. It changes no existing
## result: it only documents in tables what the main text already reports and adds one sensitivity.
## (1) Source of the income series of each country. The GDP per capita PPP is that of the Penn World Table 10.01 (rgdpe/pop,
##     chained 2017 dollars). For the countries absent from the PWT the whole series is that of the World Bank
##     (NY.GDP.PCAP.PP.CD, current international dollars, from 1990). No country combines the two series.
## (2) GN-GS comparisons among countries with EKC support with the extreme values rule of the main text
##     (|Delta post| above Q3 + 3 x IQR), for the four series, with the countries excluded in each one.
## (3) Agreement of the EKC classification between the FAO series and the Sea Around Us series.
## (4) Sensitivity: main results without the countries whose income series is that of the World Bank.
## (5) Weighted second stage without the country with the largest Cook distance.
## (6) Catch of the overseas territories: the primary FAO series does not include it, although the
##     EEZ area of the sovereign state does include that of its territories. It quantifies how much the aggregate intensity
##     of each group (Figure 2) changes when it is added, and the agreement of the EKC classification with the FAOterr series.
## Usage: Rscript scripts/23_audit_sensitivities.R
args <- commandArgs(FALSE); sd0 <- dirname(sub("--file=", "", args[grep("--file=", args)])); if(length(sd0) == 0 || sd0 == "") sd0 <- "."
source(file.path(sd0, "00_config.R"))
suppressMessages({library(dplyr); library(lmtest)})
DIR_T <- file.path(DIR_RES, "tables"); SER <- c("FAOmar", "SAU", "SAUeez", "SAUeezDom")
rd <- function(s){ d <- read.csv(file.path(DIR_RES, s, "country_results.csv")); d[d$status == "OK" & !is.na(d$grp_UNCTAD), ] }
L <- lapply(setNames(SER, SER), rd)

## ---------- (1) income source ----------
f_src <- file.path(DIR_IN, "income_source_by_country.csv"); p_master <- raw("master_all_data_with_governance.txt")
if(file.exists(p_master)){
  m <- data.table::fread(p_master, showProgress = FALSE, select = c("iso3", "year", "gdp_pc_ppp_pwt2017", "gdp_pc_ppp_wdi_cd", "gdp_pc_ppp_best"))
  m <- unique(as.data.frame(m)); m <- m[m$year >= YEAR_MIN & m$year <= YEAR_MAX & !is.na(m$gdp_pc_ppp_best), ]
  fs <- m %>% group_by(iso3) %>% summarise(years_PWT = sum(!is.na(gdp_pc_ppp_pwt2017)), years_WB = sum(is.na(gdp_pc_ppp_pwt2017) & !is.na(gdp_pc_ppp_wdi_cd)),
                                           first_year = min(year), last_year = max(year), .groups = "drop") %>%
    mutate(income_source = ifelse(years_WB == 0, "PWT 10.01", ifelse(years_PWT == 0, "World Bank (current)", "mixed")))
  write.csv(fs, f_src, row.names = FALSE)
} else fs <- read.csv(f_src)
stopifnot(!any(fs$income_source == "mixed"))
WB <- sort(fs$iso3[fs$income_source != "PWT 10.01"])
cat("Countries with a World Bank income series among the 144 fitted with FAO:", paste(intersect(WB, L$FAOmar$iso3), collapse = ", "), "\n")

## ---------- utilities ----------
## HL: Hodges-Lehmann estimator returned by wilcox.test (the same as in Table 2 of the manuscript, original Fig_5.R)
cmp <- function(d, v){ x <- d[[v]][d$grp_UNCTAD == "Global North"]; y <- d[[v]][d$grp_UNCTAD == "Global South"]; w <- wilcox.test(x, y, exact = FALSE, conf.int = TRUE)
  data.frame(variable = v, nGN = length(x), nGS = length(y), medGN = median(x), medGS = median(y), HL = unname(w$estimate), HL_lo = w$conf.int[1], HL_hi = w$conf.int[2], p_wilcoxon = w$p.value) }
## rule of the main text (original Fig_5.R): the countries with |Delta post| > Q3 + 3 x IQR among the countries with EKC support are excluded
outside <- function(e){ a <- abs(e$delta_post_per_2x[e$delta_post_per_2x < 0]); q <- quantile(a, c(.25, .75), names = FALSE); e$iso3[abs(e$delta_post_per_2x) > q[2] + 3*(q[2] - q[1])] }

## ---------- (2) 3 x IQR rule by series ----------
R2 <- bind_rows(lapply(SER, function(s){ e <- L[[s]][L[[s]]$EKC_ci == 1, ]; out <- outside(e); k <- e[!(e$iso3 %in% out), ]
  cbind(series = s, excluded = paste(sort(out), collapse = ","), bind_rows(cmp(k, "bp_income"), cmp(k, "P_time"), cmp(k, "delta_post_per_2x"))) }))
write.csv(R2, file.path(DIR_T, "TableS_3IQR_rule_by_series.csv"), row.names = FALSE)
print(R2 %>% mutate(across(where(is.numeric), ~signif(.x, 4))), row.names = FALSE)

## ---------- (3) agreement of the classification ----------
LX <- c(L, lapply(setNames(c("FAO", "FAOterr"), c("FAO", "FAOterr")), rd))   # FAO all areas; FAO with overseas territories added to the sovereign state
R3 <- bind_rows(lapply(c(SER[-1], "FAO", "FAOterr"), function(s){ m <- merge(L$FAOmar[, c("iso3", "EKC_ci")], LX[[s]][, c("iso3", "EKC_ci")], by = "iso3", suffixes = c("_FAO", "_SAU"))
  data.frame(series_A = "FAOmar", series_B = s, common_countries = nrow(m), same_status = sum(m$EKC_ci_FAO == m$EKC_ci_SAU), EKC_in_both = sum(m$EKC_ci_FAO == 1 & m$EKC_ci_SAU == 1),
             only_A = sum(m$EKC_ci_FAO == 1 & m$EKC_ci_SAU == 0), only_B = sum(m$EKC_ci_FAO == 0 & m$EKC_ci_SAU == 1),
             countries_only_A = paste(sort(m$iso3[m$EKC_ci_FAO == 1 & m$EKC_ci_SAU == 0]), collapse = ","), countries_only_B = paste(sort(m$iso3[m$EKC_ci_FAO == 0 & m$EKC_ci_SAU == 1]), collapse = ",")) }))
write.csv(R3, file.path(DIR_T, "TableS_series_agreement.csv"), row.names = FALSE); print(R3, row.names = FALSE)

## ---------- (4) without the countries with World Bank income ----------
stage2_main <- function(d, drop = character(0)){ d <- d %>% filter(is.finite(wgi_PC1_near_bp), is.finite(bp_income), is.finite(ci_lo), is.finite(ci_hi), ci_lo > 0)
  q <- quantile(d$bp_income, c(.25, .75)); out <- d$iso3[d$bp_income < q[1] - 1.5*diff(q) | d$bp_income > q[2] + 1.5*diff(q)]; d <- d[!(d$iso3 %in% c(out, drop)), ]
  d$lbp <- log10(d$bp_income); d$w <- 1/((log10(d$ci_hi) - log10(d$ci_lo))/(2*1.96))^2; f <- lm(lbp ~ wgi_PC1_near_bp, d, weights = w); s <- summary(f); ck <- cooks.distance(f)
  data.frame(s2_n = nrow(d), s2_excluded_IQR = paste(out, collapse = ","), s2_beta = coef(f)[2], s2_se = s$coefficients[2, 2], s2_p = s$coefficients[2, 4], s2_R2 = s$r.squared,
             s2_cook_max = max(ck), s2_cook_id = d$iso3[which.max(ck)], s2_shapiro_p = shapiro.test(rstandard(f))$p.value, s2_bp_test_p = bptest(f)$p.value) }
R4 <- bind_rows(lapply(SER, function(s){ d <- L[[s]][!(L[[s]]$iso3 %in% WB), ]; t <- table(factor(d$grp_UNCTAD, c("Global North", "Global South")), factor(d$EKC_ci, 0:1))
  e <- d[d$EKC_ci == 1, ]; out <- outside(e); k <- e[!(e$iso3 %in% out), ]; b <- cmp(k, "bp_income"); dp <- cmp(k, "delta_post_per_2x")
  cbind(data.frame(series = s, countries_WB_removed = sum(L[[s]]$iso3 %in% WB), EKC_WB_removed = paste(sort(L[[s]]$iso3[L[[s]]$iso3 %in% WB & L[[s]]$EKC_ci == 1]), collapse = ","),
                   GN_EKC = t[1, 2], GN_n = sum(t[1, ]), GS_EKC = t[2, 2], GS_n = sum(t[2, ]), fisher_p = fisher.test(t)$p.value, excluded_3IQR = paste(sort(out), collapse = ","),
                   bp_GN = b$medGN, bp_GS = b$medGS, bp_p = b$p_wilcoxon, dpost_nGN = dp$nGN, dpost_nGS = dp$nGS, dpost_GN = dp$medGN, dpost_GS = dp$medGS, dpost_HL = dp$HL, dpost_p = dp$p_wilcoxon),
        stage2_main(e)) }))
write.csv(R4, file.path(DIR_T, "TableS_without_WB_income_countries.csv"), row.names = FALSE)
print(R4 %>% mutate(across(where(is.numeric), ~signif(.x, 4))), row.names = FALSE)

## ---------- (5) weighted second stage without the country with the largest Cook distance ----------
R5 <- bind_rows(lapply(list(all = character(0), without_WB_income = WB), function(q){ e <- L$FAOmar[L$FAOmar$EKC_ci == 1 & !(L$FAOmar$iso3 %in% q), ]; a <- stage2_main(e); b <- stage2_main(e, a$s2_cook_id)
  data.frame(influential_country = a$s2_cook_id, cook = a$s2_cook_max, n = a$s2_n, beta = a$s2_beta, se = a$s2_se, R2 = a$s2_R2,
             n_without = b$s2_n, beta_without = b$s2_beta, se_without = b$s2_se, p_without = b$s2_p, R2_without = b$s2_R2, cook_max_without = b$s2_cook_max, cook_id_without = b$s2_cook_id) }), .id = "country_set")
write.csv(R5, file.path(DIR_T, "TableS_second_stage_without_influential.csv"), row.names = FALSE); print(R5 %>% mutate(across(where(is.numeric), ~signif(.x, 4))), row.names = FALSE)

## ---------- (6) catch of the overseas territories in the FAO series ----------
f_terr <- file.path(DIR_T, "TableS_territory_catch_FAO.csv")
if(file.exists(P_FAO_CSV)){
  suppressMessages(library(data.table))
  ## the same territories that 01_build_inputs.R assigns to the sovereign state in the FAOterr series
  terr <- list(FRA=c("PYF","NCL","WLF","REU","GLP","MTQ","GUF","MYT","SPM","BLM","MAF"), DNK=c("GRL","FRO"), USA=c("GUM","PRI","VIR","ASM","MNP","UMI"),
    GBR=c("FLK","SHN","BMU","CYM","VGB","AIA","MSR","TCA","GIB","IOT","PCN","GGY","JEY","IMN"), NLD=c("ABW","CUW","SXM","BES"), NZL=c("COK","NIU","TKL"), AUS=c("CCK","CXR","NFK","HMD"), CHN=c("HKG","MAC"))
  tmap <- setNames(rep(names(terr), lengths(terr)), unlist(terr))
  cg <- fread(P_FAO_CTRY, select = c("UN_Code", "ISO3_Code")); cg[, code := as.integer(UN_Code)]
  fr <- fread(P_FAO_CSV, showProgress = FALSE); setnames(fr, c("code", "species", "area", "measure", "year", "value", "status"))
  fr <- fr[measure == "Q_tlw" & area >= 18 & year >= YEAR_MIN & year <= YEAR_MAX]; fr[, code := as.integer(code)]
  x <- merge(fr[, .(t = sum(value, na.rm = TRUE)), by = .(code, year)], unique(cg[, .(code, iso3 = ISO3_Code)]), by = "code")
  a <- as.data.frame(x[iso3 %in% names(tmap), .(terr_t = sum(t)), by = .(iso3 = unname(tmap[iso3]), year)])
  pn <- read.csv(file.path(DIR_IN, "panel_FAOmar.csv")); g <- read.csv(file.path(DIR_IN, "groups_GN_GS.csv"))
  d <- merge(pn, g[, c("iso3", "grp_UNCTAD")], by = "iso3"); d <- d[!is.na(d$landings_t) & d$landings_t > 0 & !is.na(d$gdp_pc_ppp_best) & !is.na(d$eez_km2) & !is.na(d$grp_UNCTAD), ]
  d <- merge(d, a, by = c("iso3", "year"), all.x = TRUE); d$terr_t[is.na(d$terr_t)] <- 0
  ag <- function(z, nm) z %>% group_by(year) %>% summarise(I = sum(landings_t)/sum(eez_km2), I_terr = sum(landings_t + terr_t)/sum(eez_km2), .groups = "drop") %>%
    summarise(group = nm, increase_pct_min = min(100*(I_terr/I - 1)), increase_pct_median = median(100*(I_terr/I - 1)), increase_pct_max = max(100*(I_terr/I - 1)),
              year_of_max = year[which.max(I)], year_of_max_with_territories = year[which.max(I_terr)], I_2019 = I[year == 2019], I_2019_with_territories = I_terr[year == 2019])
  R6 <- bind_rows(ag(d, "All"), ag(d[d$grp_UNCTAD == "Global North", ], "Global North"), ag(d[d$grp_UNCTAD == "Global South", ], "Global South"))
  write.csv(R6, f_terr, row.names = FALSE)
} else R6 <- read.csv(f_terr)
print(R6 %>% mutate(across(where(is.numeric), ~signif(.x, 4))), row.names = FALSE)

## ---------- slope before the breakpoint with and without the extreme values (text, section 3.5) ----------
e <- L$FAOmar[L$FAOmar$EKC_ci == 1, ]; for(ex in list(character(0), outside(e))){ k <- e[!(e$iso3 %in% ex), ]; r <- cmp(k, "delta_pre_per_2x")
  cat(sprintf("Delta pre, FAO, excluded [%s]: n %d/%d, median GN %.2f, GS %.2f, p = %.4f\n", paste(ex, collapse = ","), r$nGN, r$nGS, r$medGN, r$medGS, r$p_wilcoxon)) }
