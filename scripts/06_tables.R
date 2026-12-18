## Manuscript and supplementary tables (CSV + one .xlsx with all sheets). Primary FAOmar; SAU separately.
args <- commandArgs(FALSE); sd1 <- dirname(sub("--file=","",args[grep("--file=",args)])); if(length(sd1)==0||sd1=="") sd1<-"."
source(file.path(sd1,"05_common.R")); TD <- file.path(DIR_RES, "tables"); dir.create(TD, FALSE, TRUE); SH <- list()
sv <- function(df, nm){ write.csv(df, file.path(TD, paste0(nm, ".csv")), row.names = FALSE); SH[[nm]] <<- df; invisible(df) }
f3 <- function(x) signif(x, 4)
## Table 1 (FAOmar and SAU)
T1 <- read.csv(file.path(DIR_RES, "Table1_replacement.csv")); lab <- c(bp_income = "Breakpoint income (USD)", P_time = "Breakpoint timing (P_time)", delta_post = "Post-break decline (delta_post, log10 per doubling)")
mk1 <- function(s) T1 %>% filter(series == s) %>% transmute(Metric = lab[variable], n_GN = nGN, n_GS = nGS, GN_median = f3(medGN), GN_IQR = f3(iqrGN), GS_median = f3(medGS), GS_IQR = f3(iqrGS), HL_shift_GN_minus_GS = f3(HL), HL_CI95_lo = f3(HL_lo), HL_CI95_hi = f3(HL_hi), Wilcoxon_p = signif(p_wilcoxon, 3))
sv(mk1("FAOmar"), "Table1_FAOmar"); sv(mk1("SAU"), "Table1_SAU_sensitivity")
## Table 2 (12 countries)
f4 <- read.csv(file.path(DIR_RES, "fig4_values.csv")); sv(f4 %>% transmute(Country = country, ISO3 = iso3, Group = group, Breakpoint_income_USD = round(bp_income), Delta_post_log10_per_doubling = round(delta_post_per_2x, 3), Pct_change_per_doubling = round(pct_post_per_2x, 1), Davies_p = signif(davies_p, 3), p_AR1_prewhitened = signif(ar_p, 3)), "Table2_12_countries")
## Table S countries (all fitted, both series in sheets)
mkS <- function(src){ r <- add_traj(load_src(src)); r %>% transmute(ISO3 = iso3, Country = country, Group_UNCTAD = grp_UNCTAD, Status = status, N_years = n, Years = ifelse(is.na(y_min), NA, paste0(y_min, "-", y_max)), Breakpoint_income_USD = round(bp_income), CI95_lo = round(ci_lo), CI95_hi = round(ci_hi), CI_inside_range = ci_in_range, Davies_p = signif(davies_p, 3), p_AR1 = signif(ar_p, 3), AR1_rho = round(ar_rho, 3),
  Slope_pre = round(slope_pre, 3), Slope_post = round(slope_post, 3), Delta_pre_per_2x = round(delta_pre_per_2x, 3), Delta_post_per_2x = round(delta_post_per_2x, 3), Pct_post_per_2x = round(pct_post_per_2x, 1), P_time = round(P_time, 3), Breakpoint_year = bp_year, EKC_ci = EKC_ci, EKC_AR = EKC_AR, Trajectory = as.character(trajectory), WGI_PC1_near_bp = round(wgi_PC1_near_bp, 3), WGI_year = wgi_year_near_bp, Breakpoint_before_1996 = bp_pre1996) %>% arrange(Group_UNCTAD, Country) }
sv(mkS(MAIN), "TableS_countries_FAOmar"); sv(mkS(SENS), "TableS_countries_SAU")
## second stage
se <- bind_rows(lapply(c(MAIN, SENS), function(s) read.csv(file.path(DIR_RES, s, "second_stage.csv")))); sv(se %>% mutate(across(where(is.numeric), f3)), "TableS_second_stage")
sd_ <- bind_rows(lapply(c(MAIN, SENS), function(s) read.csv(file.path(DIR_RES, s, "second_stage_with_group_dummy.csv")))); sv(sd_ %>% mutate(across(where(is.numeric), f3)), "TableS_second_stage_group_dummy")
## non-EKC classification
cl <- bind_rows(lapply(c(MAIN, SENS), function(s){ r <- add_traj(load_src(s)) %>% filter(status == "OK", !is.na(group), EKC_ci == 0); cbind(source = s, as.data.frame(table(group = r$group, trajectory = r$trajectory))) })); sv(cl %>% tidyr::pivot_wider(names_from = trajectory, values_from = Freq), "TableS_nonEKC_classification")
## delta_post sensitivity
sens <- bind_rows(lapply(c("FAO","FAOmar","FAOterr","SAU"), function(s) read.csv(file.path(DIR_RES, s, "comparison_GN_GS.csv")))) %>% filter(variable == "delta_post") %>% select(series, group, country_set, outliers, nGN, nGS, medGN, medGS, HL, HL_lo, HL_hi, p_wilcoxon, p_perm_median, cliffs_delta, TOST_p_m010, TOST_p_m015, equiv_m010, equiv_m015) %>% mutate(across(where(is.numeric), f3))
sv(sens, "TableS_delta_post_sensitivity")
## PCA WGI
ld <- read.csv(file.path(DIR_IN, "pca_wgi_loadings.csv")); ve <- read.csv(file.path(DIR_IN, "pca_wgi_variance.csv")); sv(ld %>% mutate(across(where(is.numeric), ~round(., 4))), "TableS_PCA_WGI_loadings"); sv(ve %>% mutate(across(where(is.numeric), ~round(., 4))), "TableS_PCA_WGI_variance")
writexl::write_xlsx(lapply(SH, as.data.frame), file.path(DIR_RES, "Manuscript_tables.xlsx")); cat("Tables:", paste(names(SH), collapse = ", "), "\n")
