## 20_governance_income.R
## (1) Corrects the code matching of the WGI. The WGI database uses ROM (Romania), ZAR (D. R. of the Congo), WBG (Palestine) and
##     TMP (Timor-Leste); the panel uses the ISO3 codes ROU, COD, PSE and TLS, so those countries were left without PC1.
##     The PC1 of those countries is computed with the SAME linear combination of the original PCA (recovered by regression of the
##     stored PC1 on the six indicators; R2 = 1). The inputs and country_results.csv of each series are patched
##     (previous copy in country_results_before_wgi_patch.csv). The segmented regressions do not use the WGI and do not change.
## (2) Redoes the second stage (same models as 02_master_reanalysis.R) with the corrected PC1.
## (3) New analyses on governance and income:
##     a) breakpoint income ~ PC1, controlling for the income level of the country itself (median of the log10 income of its series);
##     b) relative position of the breakpoint within the log-income range of the country;
##     c) EKC occurrence (logistic) ~ mean PC1 1996-2019 + maximum income reached.
## Usage: Rscript 20_governance_income.R
args <- commandArgs(FALSE); sd <- dirname(sub("--file=","",args[grep("--file=",args)])); if(length(sd)==0||sd=="") sd<-"."
source(file.path(sd,"00_config.R"))
suppressPackageStartupMessages({library(dplyr); library(tidyr); library(sandwich); library(lmtest)})
set.seed(20260301); BB <- 2000L
TD <- file.path(DIR_RES, "tables"); SRCS <- c("FAOmar","SAU","SAUeez","SAUeezDom","FAO","FAOterr")
MAP <- c(ROM = "ROU", ZAR = "COD", WBG = "PSE", TMP = "TLS")

## ---------- (1) PC1 of the countries with a different code ----------
ind <- c("wgi_cc","wgi_ge","wgi_pv","wgi_rl","wgi_rq","wgi_va")
m <- unique(as.data.frame(data.table::fread(P_MASTER_TXT, select = c("iso3","year", ind, "PC1")))); m <- m[complete.cases(m), ]
fpc <- lm(reformulate(ind, "PC1"), m); cat("PC1 ~ 6 indicators: R2 =", signif(summary(fpc)$r.squared, 8), "| n =", nrow(m), "\n"); stopifnot(summary(fpc)$r.squared > 0.999999)
w <- read.delim(P_WGI, stringsAsFactors = FALSE) %>% filter(code %in% names(MAP)) %>%
  mutate(iso3 = MAP[code], indicator = paste0("wgi_", indicator), estimate = suppressWarnings(as.numeric(estimate))) %>% select(iso3, year, indicator, estimate) %>%
  pivot_wider(names_from = indicator, values_from = estimate)
w <- w[complete.cases(w[, ind]), ]; w$PC1 <- as.numeric(predict(fpc, w)); w <- w %>% filter(year >= YEAR_MIN, year <= YEAR_MAX) %>% select(iso3, year, PC1)
write.csv(w, file.path(DIR_IN, "wgi_pc1_code_patch.csv"), row.names = FALSE)
cat("PC1 recovered:", paste(names(table(w$iso3)), table(w$iso3), collapse = "; "), "country-years | range of years", range(w$year), "\n")
patch_panel <- function(f){ if(!file.exists(f)) return(invisible()); d <- read.csv(f); if(!("PC1" %in% names(d))) return(invisible())
  k <- match(paste(d$iso3, d$year), paste(w$iso3, w$year)); fill <- is.na(d$PC1) & !is.na(k); d$PC1[fill] <- w$PC1[k[fill]]; write.csv(d, f, row.names = FALSE); cat(sprintf("  %-42s +%d values\n", basename(dirname(f)) %>% paste0("/", basename(f)), sum(fill))) }
patch_panel(file.path(DIR_IN, "covariates_gdp_wgi_eez.csv"))
for(s in SRCS){ patch_panel(file.path(DIR_IN, paste0("panel_", s, ".csv"))); patch_panel(file.path(DIR_RES, s, "used_panel.csv")) }
for(s in SRCS){ f <- file.path(DIR_RES, s, "country_results.csv"); if(!file.exists(f)) next; r <- read.csv(f)
  bk <- file.path(DIR_RES, s, "country_results_before_wgi_patch.csv"); if(!file.exists(bk)) write.csv(r, bk, row.names = FALSE)
  nfix <- 0; for(i in which(r$status == "OK" & is.na(r$wgi_PC1_near_bp) & r$iso3 %in% w$iso3)){ dd <- w[w$iso3 == r$iso3[i], ]; k <- which.min(abs(dd$year - r$bp_year[i])); r$wgi_PC1_near_bp[i] <- dd$PC1[k]; r$wgi_year_near_bp[i] <- dd$year[k]; nfix <- nfix + 1 }
  write.csv(r, f, row.names = FALSE); cat(sprintf("  %-10s country_results: %d countries with new PC1; EKC without PC1 now: %s\n", s, nfix, paste(r$iso3[r$status == "OK" & r$EKC_ci == 1 & is.na(r$wgi_PC1_near_bp)], collapse = ",")) ) }

## ---------- (2) second stage (identical to 02_master_reanalysis.R) ----------
stage2 <- function(d, label, SRC, wls = FALSE){
  d <- d %>% filter(is.finite(wgi_PC1_near_bp), is.finite(bp_income)); if(nrow(d) < 8) return(NULL)
  d$lbp <- log10(d$bp_income); d$se <- (log10(d$ci_hi) - log10(d$ci_lo))/(2*1.96); d$w <- 1/d$se^2
  f <- if(wls) lm(lbp ~ wgi_PC1_near_bp, d, weights = w) else lm(lbp ~ wgi_PC1_near_bp, d); s <- summary(f); n <- nrow(d)
  hc <- coeftest(f, vcov. = vcovHC(f, "HC3")); ck <- cooks.distance(f); sw <- tryCatch(shapiro.test(rstandard(f))$p.value, error = function(e) NA); bpv <- tryCatch(bptest(f)$p.value, error = function(e) NA)
  bs_ci <- r2ci <- c(NA, NA); if(!wls){ bs <- replicate(BB, { i <- sample(n, replace = TRUE); dd <- d[i, ]; if(length(unique(dd$wgi_PC1_near_bp)) < 3) c(NA, NA) else { ff <- lm(lbp ~ wgi_PC1_near_bp, dd); c(coef(ff)[2], summary(ff)$r.squared) } })
    bs_ci <- quantile(bs[1, ], c(.025, .975), na.rm = TRUE); r2ci <- quantile(bs[2, ], c(.025, .975), na.rm = TRUE) }
  data.frame(series = SRC, model = label, n = n, beta = coef(f)[2], se_HC3 = hc[2,2], p_HC3 = hc[2,4], p_classic = s$coefficients[2,4], intercept = coef(f)[1], R2 = s$r.squared, R2_adj = s$adj.r.squared,
    pct_per_unit = 100*(10^coef(f)[2]-1), boot_beta_lo = bs_ci[1], boot_beta_hi = bs_ci[2], boot_R2_lo = r2ci[1], boot_R2_hi = r2ci[2],
    cook_max = max(ck), cook_id = d$iso3[which.max(ck)], n_cook_gt_4n = sum(ck > 4/n), shapiro_p = sw, bp_test_p = bpv, resid_se = s$sigma, rstudent_max = max(abs(rstudent(f)))) }
## model of the main text (Fig_7v2.R): weighted 1/SE^2 after removing breakpoint incomes outside 1.5 x IQR
stage2_main <- function(d, SRC){ d <- d %>% filter(is.finite(wgi_PC1_near_bp), is.finite(bp_income), is.finite(ci_lo), is.finite(ci_hi), ci_lo > 0)
  q <- quantile(d$bp_income, c(.25, .75)); out <- d$iso3[d$bp_income < q[1] - 1.5*diff(q) | d$bp_income > q[2] + 1.5*diff(q)]; d <- d[!(d$iso3 %in% out), ]
  d$lbp <- log10(d$bp_income); d$w <- 1/((log10(d$ci_hi) - log10(d$ci_lo))/(2*1.96))^2; f <- lm(lbp ~ wgi_PC1_near_bp, d, weights = w); s <- summary(f); ck <- cooks.distance(f)
  data.frame(series = SRC, model = "WLS_filter_1.5IQR (main text)", n = nrow(d), excluded_IQR = paste(out, collapse = ","), intercept = coef(f)[1], beta = coef(f)[2], se = s$coefficients[2,2], p = s$coefficients[2,4],
             R2 = s$r.squared, R2_adj = s$adj.r.squared, pct_per_unit = 100*(10^coef(f)[2]-1), cook_max = max(ck), cook_id = d$iso3[which.max(ck)], shapiro_p = shapiro.test(rstandard(f))$p.value, bp_test_p = bptest(f)$p.value) }
S2 <- list(); SD <- list(); SM <- list()
for(s in SRCS){ r <- read.csv(file.path(DIR_RES, s, "country_results.csv")); OKd <- r %>% filter(status == "OK", !is.na(grp_UNCTAD)); base <- OKd %>% filter(EKC_ci == 1)
  L <- list(stage2(base, "OLS_HC3_EKC_ci_all", s), stage2(base, "WLS_1/var_EKC_ci_all", s, TRUE), stage2(base %>% filter(!bp_pre1996), "OLS_HC3_EKC_ci_bp>=1996", s), stage2(base %>% filter(!bp_pre1996), "WLS_EKC_ci_bp>=1996", s, TRUE),
            stage2(OKd %>% filter(EKC_AR == 1), "OLS_HC3_EKC_AR", s), stage2(OKd %>% filter(EKC_bh == 1), "OLS_HC3_EKC_bh", s), stage2(base %>% filter(abs(delta_post_per_2x) <= 1), "OLS_HC3_EKC_ci_without_absdelta_gt1", s))
  for(g in c("Global North","Global South")) L[[length(L)+1]] <- stage2(base %>% filter(grp_UNCTAD == g), paste0("OLS_HC3_within_", g), s)
  one <- bind_rows(L); write.csv(one, file.path(DIR_RES, s, "second_stage.csv"), row.names = FALSE); S2[[s]] <- one
  b2 <- base %>% filter(is.finite(wgi_PC1_near_bp)) %>% mutate(lbp = log10(bp_income)); fd <- lm(lbp ~ wgi_PC1_near_bp + grp_UNCTAD, b2); hd <- coeftest(fd, vcov. = vcovHC(fd, "HC3"))
  fdf <- data.frame(series = s, term = rownames(hd), est = hd[,1], se_HC3 = hd[,2], p_HC3 = hd[,4], n = nrow(b2), R2 = summary(fd)$r.squared, R2_adj = summary(fd)$adj.r.squared)
  write.csv(fdf, file.path(DIR_RES, s, "second_stage_with_group_dummy.csv"), row.names = FALSE); SD[[s]] <- fdf; SM[[s]] <- stage2_main(base, s) }
write.csv(bind_rows(S2[c("FAOmar","SAU")]), file.path(TD, "TableS_second_stage.csv"), row.names = FALSE)
write.csv(bind_rows(SD[c("FAOmar","SAU")]), file.path(TD, "TableS_second_stage_group_dummy.csv"), row.names = FALSE)
SMd <- bind_rows(SM); write.csv(SMd, file.path(TD, "TableS_second_stage_main_model.csv"), row.names = FALSE)
cat("\n--- Model of the main text (WLS, filter 1.5 x IQR) ---\n"); print(SMd %>% mutate(across(where(is.numeric), ~signif(., 4))), row.names = FALSE)
cat("\n--- Unweighted models (FAOmar) ---\n"); print(S2$FAOmar %>% select(model, n, beta, se_HC3, p_HC3, R2, pct_per_unit, cook_max, shapiro_p, bp_test_p) %>% mutate(across(where(is.numeric), ~signif(., 3))), row.names = FALSE)

## ---------- (3) governance and income ----------
hc3 <- function(f){ ct <- coeftest(f, vcov. = vcovHC(f, "HC3")); data.frame(term = rownames(ct), est = ct[,1], se_HC3 = ct[,2], p_HC3 = ct[,4]) }
A <- list(); Bq <- list(); LG <- list()
for(s in c("FAOmar","SAU","SAUeez","SAUeezDom")){ r <- read.csv(file.path(DIR_RES, s, "country_results.csv")) %>% filter(status == "OK", !is.na(grp_UNCTAD)); u <- read.csv(file.path(DIR_RES, s, "used_panel.csv"))
  cv <- u %>% group_by(iso3) %>% summarise(lmin = min(x), lmax = max(x), lmed = median(x), pc1_mean = mean(PC1, na.rm = TRUE), .groups = "drop")
  d <- r %>% left_join(cv, by = "iso3") %>% mutate(lbp = log10(bp_income), P_inc = (lbp - lmin)/(lmax - lmin), GS = as.integer(grp_UNCTAD == "Global South"))
  e <- d %>% filter(EKC_ci == 1, is.finite(wgi_PC1_near_bp))
  ## a) breakpoint income
  mods <- list("lbp ~ PC1" = lbp ~ wgi_PC1_near_bp, "lbp ~ median income" = lbp ~ lmed, "lbp ~ PC1 + median income" = lbp ~ wgi_PC1_near_bp + lmed, "relative position ~ PC1" = P_inc ~ wgi_PC1_near_bp)
  for(nm in names(mods)){ f <- lm(mods[[nm]], e); h <- hc3(f); X <- model.matrix(f)[, -1, drop = FALSE]
    A[[length(A)+1]] <- cbind(series = s, model = nm, n = nobs(f), h[-1, ], R2 = summary(f)$r.squared, shapiro_p = shapiro.test(rstandard(f))$p.value, bp_test_p = bptest(f)$p.value, cook_max = max(cooks.distance(f)),
                             VIF = if(ncol(X) == 2) 1/(1 - cor(X[,1], X[,2])^2) else NA, row.names = NULL) }
  ## b) relative position by group (all countries with EKC)
  ek <- d %>% filter(EKC_ci == 1); wt <- wilcox.test(P_inc ~ grp_UNCTAD, ek, exact = FALSE, conf.int = TRUE)
  Bq[[s]] <- data.frame(series = s, nGN = sum(ek$grp_UNCTAD == "Global North"), nGS = sum(ek$grp_UNCTAD == "Global South"), P_inc_GN = median(ek$P_inc[ek$grp_UNCTAD == "Global North"]), P_inc_GS = median(ek$P_inc[ek$grp_UNCTAD == "Global South"]),
                        HL = unname(wt$estimate), p_wilcoxon = wt$p.value, median_income_GN = 10^median(ek$lmed[ek$grp_UNCTAD == "Global North"]), median_income_GS = 10^median(ek$lmed[ek$grp_UNCTAD == "Global South"]),
                        cor_lbp_lmed = cor(ek$lbp, ek$lmed), cor_PC1_lmed = cor(e$wgi_PC1_near_bp, e$lmed))
  ## c) EKC occurrence
  g <- d %>% filter(is.finite(pc1_mean)); auc <- function(f){ p <- fitted(f); y <- f$y; mean(outer(p[y == 1], p[y == 0], ">") + 0.5*outer(p[y == 1], p[y == 0], "==")) }
  lm_ <- list("EKC ~ PC1" = EKC_ci ~ pc1_mean, "EKC ~ maximum income" = EKC_ci ~ lmax, "EKC ~ PC1 + maximum income" = EKC_ci ~ pc1_mean + lmax, "EKC ~ PC1 + maximum income + group" = EKC_ci ~ pc1_mean + lmax + GS,
              "EKC ~ PC1 + median income" = EKC_ci ~ pc1_mean + lmed, "EKC (AR) ~ PC1 + maximum income" = EKC_AR ~ pc1_mean + lmax)
  for(nm in names(lm_)){ f <- glm(lm_[[nm]], binomial, g); ct <- summary(f)$coefficients
    LG[[length(LG)+1]] <- data.frame(series = s, model = nm, n = nobs(f), events = sum(f$y), term = rownames(ct)[-1], OR = exp(ct[-1,1]), OR_lo = exp(ct[-1,1] - 1.96*ct[-1,2]), OR_hi = exp(ct[-1,1] + 1.96*ct[-1,2]), p = ct[-1,4],
                                     AIC = AIC(f), AUC = auc(f), dev_df = deviance(f)/df.residual(f), cor_PC1_lmax = cor(g$pc1_mean, g$lmax), row.names = NULL) } }
A <- bind_rows(A); Bq <- bind_rows(Bq); LG <- bind_rows(LG)
write.csv(A, file.path(TD, "TableS_breakpoint_governance_income.csv"), row.names = FALSE); write.csv(Bq, file.path(TD, "TableS_relative_breakpoint_position.csv"), row.names = FALSE); write.csv(LG, file.path(TD, "TableS_logistic_EKC.csv"), row.names = FALSE)
sg <- function(d) d %>% mutate(across(where(is.numeric), ~signif(., 3)))
cat("\n--- a) Breakpoint income: governance and income of the country ---\n"); print(sg(A %>% select(series, model, n, term, est, se_HC3, p_HC3, R2, shapiro_p, bp_test_p, cook_max, VIF)), row.names = FALSE)
cat("\n--- b) Relative position of the breakpoint ---\n"); print(sg(Bq), row.names = FALSE)
cat("\n--- c) EKC occurrence (logistic) ---\n"); print(sg(LG %>% select(series, model, n, events, term, OR, OR_lo, OR_hi, p, AIC, AUC, dev_df)), row.names = FALSE)


## ---------- (4) group x series: difference of Delta post between the series by fleet and the series within the EEZ (SAU) ----------
## EEZ_own_fleet: national fleet minus national fleet within its EEZ; the difference of catch between both series is exactly the catch of the fleet in EEZs of other countries.
## EEZ_all_fleets: national fleet minus all fleets within the EEZ; it also includes the catch of foreign fleets in the EEZ.
## Sets: all countries fitted in both series, and countries with EKC support in both series.
rdx <- function(sr) read.csv(file.path(DIR_RES, sr, "country_results.csv")) %>% filter(status == "OK", !is.na(grp_UNCTAD))
a <- rdx("SAU") %>% select(iso3, grp_UNCTAD, d_fleet = delta_post_per_2x, e_fleet = EKC_ci); GGX <- c("Global North", "Global South")
gx1 <- function(sr, lab, ekc){ b <- rdx(sr) %>% select(iso3, d_eez = delta_post_per_2x, e_eez = EKC_ci); gs <- inner_join(a, b, by = "iso3") %>% mutate(dif = d_fleet - d_eez)
  if (ekc) gs <- gs[gs$e_fleet == 1 & gs$e_eez == 1, ]
  w <- wilcox.test(dif ~ grp_UNCTAD, gs, exact = FALSE, conf.int = TRUE); pp <- function(k) wilcox.test(gs$d_fleet[gs$grp_UNCTAD == k], gs$d_eez[gs$grp_UNCTAD == k], paired = TRUE, exact = FALSE)$p.value
  data.frame(comparison = lab, country_set = ifelse(ekc, "EKC_in_both", "all"), nGN = sum(gs$grp_UNCTAD == GGX[1]), nGS = sum(gs$grp_UNCTAD == GGX[2]),
             median_diff_GN = median(gs$dif[gs$grp_UNCTAD == GGX[1]]), median_diff_GS = median(gs$dif[gs$grp_UNCTAD == GGX[2]]),
             med_fleet_GN = median(gs$d_fleet[gs$grp_UNCTAD == GGX[1]]), med_eez_GN = median(gs$d_eez[gs$grp_UNCTAD == GGX[1]]), med_fleet_GS = median(gs$d_fleet[gs$grp_UNCTAD == GGX[2]]), med_eez_GS = median(gs$d_eez[gs$grp_UNCTAD == GGX[2]]),
             HL = unname(w$estimate), HL_lo = w$conf.int[1], HL_hi = w$conf.int[2], p_wilcoxon = w$p.value, p_paired_GN = pp(GGX[1]), p_paired_GS = pp(GGX[2])) }
GX <- suppressWarnings(bind_rows(gx1("SAUeezDom", "EEZ_own_fleet", FALSE), gx1("SAUeezDom", "EEZ_own_fleet", TRUE), gx1("SAUeez", "EEZ_all_fleets", FALSE), gx1("SAUeez", "EEZ_all_fleets", TRUE)))
write.csv(GX, file.path(TD, "TableS_group_by_series_delta_post.csv"), row.names = FALSE); cat("\n--- Group x series (fleet - EEZ, SAU) ---\n"); print(sg(GX), row.names = FALSE)
