## 27_management_index.R
## Relation between EKC support and a specific fisheries management index.
## Index: Fisheries Management Index (FMI) of Melnychuk et al. (2017), 28 countries, weighted and adjusted values from their Table S2
## (data_external/FMI_Melnychuk_2017_TableS2.csv). It is a cross section of around 2015-2016, later than almost all the breakpoints.
## Analysis fixed before looking at the results, with the same design as the occurrence model with general governance (Table S5c):
##   (a) FMI of the countries with and without EKC support (Wilcoxon rank sum);
##   (b) logistic regression of EKC support on the FMI (per 0.1 units), alone and with the maximum income reached (log10);
##   (c) Spearman correlation of the FMI with general governance (mean WGI PC1 from 1996 to 2019) and with the maximum income.
## For the four catch series. Usage: Rscript scripts/27_management_index.R   (after 02 and 20)
args <- commandArgs(FALSE); sd0 <- dirname(sub("--file=", "", args[grep("--file=", args)])); if (length(sd0) == 0 || sd0 == "") sd0 <- "."
source(file.path(sd0, "00_config.R")); suppressMessages(library(dplyr)); DIR_T <- file.path(DIR_RES, "tables"); SER <- c("FAOmar", "SAU", "SAUeez", "SAUeezDom")
fmi <- read.csv(file.path(dirname(DIR_RES), "data_external", "FMI_Melnychuk_2017_TableS2.csv"))
auc <- function(y, p){ r <- rank(p); n1 <- sum(y == 1); n0 <- sum(y == 0); (sum(r[y == 1]) - n1*(n1 + 1)/2)/(n1*n0) }
one_series <- function(s){ res <- read.csv(file.path(DIR_RES, s, "country_results.csv")) %>% filter(status == "OK", !is.na(grp_UNCTAD)); pn <- read.csv(file.path(DIR_RES, s, "used_panel.csv"))
  cv <- pn %>% group_by(iso3) %>% summarise(lmax = max(x), wgi = mean(PC1, na.rm = TRUE), .groups = "drop")
  d <- merge(merge(res[, c("iso3", "grp_UNCTAD", "EKC_ci")], cv, by = "iso3"), fmi[, c("iso3", "FMI")], by = "iso3"); d$f10 <- d$FMI*10
  w <- suppressWarnings(wilcox.test(FMI ~ EKC_ci, d, exact = FALSE)); m1 <- glm(EKC_ci ~ f10, binomial, d); m2 <- glm(EKC_ci ~ f10 + lmax, binomial, d)
  ci <- function(m, k){ b <- coef(summary(m))[k, ]; c(OR = exp(b[1]), lo = exp(b[1] - 1.96*b[2]), hi = exp(b[1] + 1.96*b[2]), p = b[4]) }
  c1 <- ci(m1, "f10"); c2 <- ci(m2, "f10"); c3 <- ci(m2, "lmax")
  data.frame(series = s, countries = nrow(d), GN = sum(d$grp_UNCTAD == "Global North"), GS = sum(d$grp_UNCTAD == "Global South"), EKC = sum(d$EKC_ci == 1), without_EKC = sum(d$EKC_ci == 0),
    FMI_EKC = median(d$FMI[d$EKC_ci == 1]), FMI_without_EKC = median(d$FMI[d$EKC_ci == 0]), p_wilcoxon = w$p.value,
    OR_FMI = c1[1], OR_FMI_lo = c1[2], OR_FMI_hi = c1[3], p_FMI = c1[4], AIC_1 = AIC(m1), AUC_1 = auc(d$EKC_ci, fitted(m1)),
    OR_FMI_adj = c2[1], OR_FMI_adj_lo = c2[2], OR_FMI_adj_hi = c2[3], p_FMI_adj = c2[4], OR_income = c3[1], p_income = c3[4], AIC_2 = AIC(m2), AUC_2 = auc(d$EKC_ci, fitted(m2)), dev_df_2 = deviance(m2)/df.residual(m2),
    rho_FMI_WGI = cor(d$FMI, d$wgi, method = "spearman", use = "complete.obs"), rho_FMI_income = cor(d$FMI, d$lmax, method = "spearman"),
    EKC_GN = sum(d$EKC_ci == 1 & d$grp_UNCTAD == "Global North"), EKC_GS = sum(d$EKC_ci == 1 & d$grp_UNCTAD == "Global South"),
    FMI_GN = median(d$FMI[d$grp_UNCTAD == "Global North"]), FMI_GS = median(d$FMI[d$grp_UNCTAD == "Global South"]), p_FMI_group = suppressWarnings(wilcox.test(FMI ~ grp_UNCTAD, d, exact = FALSE))$p.value, row.names = NULL) }
R <- bind_rows(lapply(SER, one_series)); write.csv(R, file.path(DIR_T, "TableS_management_index_FMI.csv"), row.names = FALSE)
print(as.data.frame(R %>% mutate(across(where(is.numeric), ~signif(.x, 3)))), row.names = FALSE)
d <- merge(read.csv(file.path(DIR_RES, "FAOmar", "country_results.csv"))[, c("iso3", "grp_UNCTAD", "EKC_ci")], fmi[, c("iso3", "FMI")], by = "iso3")
cat("Countries with FMI outside the FAO panel:", paste(setdiff(fmi$iso3, d$iso3), collapse = " "), "\n"); cat("EKC (FAO):", paste(sort(d$iso3[d$EKC_ci == 1]), collapse = " "), "\nWithout EKC:", paste(sort(d$iso3[d$EKC_ci == 0]), collapse = " "), "\n")
