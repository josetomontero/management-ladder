## 09: comparison FAO marine vs SAU as a central result: CSV tables, xlsx sheet and figure (original theme: theme_classic, blue #0072B2 / orange #D55E00)
args <- commandArgs(FALSE); sd1 <- dirname(sub("--file=","",args[grep("--file=",args)])); if(length(sd1)==0||sd1=="") sd1<-"."
source(file.path(sd1,"00_config.R")); suppressMessages({library(dplyr);library(tidyr);library(ggplot2);library(scales);library(patchwork);library(countrycode);library(openxlsx)})
select <- dplyr::select; TD <- file.path(DIR_RES, "tables"); dir.create(TD, FALSE, TRUE)
rdS <- function(s, f) read.csv(file.path(DIR_RES, s, f)); M <- "FAOmar"; S <- "SAU"
nmc <- function(i){ n <- countrycode(i, "iso3c", "country.name", warn = FALSE); n[i == "TWN"] <- "Taiwan"; n }
rM <- rdS(M, "country_results.csv"); rS <- rdS(S, "country_results.csv"); rM$country <- nmc(rM$iso3); rS$country <- nmc(rS$iso3)
fm <- function(x, d = 3) formatC(x, format = "f", digits = d); fp <- function(p) ifelse(p < 1e-3, formatC(p, format = "e", digits = 1), formatC(p, format = "f", digits = 3))
OK <- function(r) r %>% filter(status == "OK", !is.na(grp_UNCTAD))
## ---------------- (1) side by side table ----------------
rows <- list(); add <- function(block, measure, m, s) rows[[length(rows) + 1]] <<- data.frame(block = block, measure = measure, FAOmar = as.character(m), SAU = as.character(s), stringsAsFactors = FALSE)
for(g in c("Global North", "Global South")) add("n fitted", paste("countries OK", g), sum(OK(rM)$grp_UNCTAD == g), sum(OK(rS)$grp_UNCTAD == g))
fM <- rdS(M, "EKC_frequency_fisher.csv") %>% filter(group == "UNCTAD"); fS <- rdS(S, "EKC_frequency_fisher.csv") %>% filter(group == "UNCTAD")
for(d in c("EKC_ci", "EKC_AR", "EKC_AR_bh")){ a <- fM[fM$definition == d, ]; b <- fS[fS$definition == d, ]
  add("EKC (UNCTAD)", paste0(d, ": GN n/N (%)"), paste0(a$GN_EKC, "/", a$GN_n, " (", fm(a$pct_GN, 1), "%)"), paste0(b$GN_EKC, "/", b$GN_n, " (", fm(b$pct_GN, 1), "%)"))
  add("EKC (UNCTAD)", paste0(d, ": GS n/N (%)"), paste0(a$GS_EKC, "/", a$GS_n, " (", fm(a$pct_GS, 1), "%)"), paste0(b$GS_EKC, "/", b$GS_n, " (", fm(b$pct_GS, 1), "%)"))
  add("EKC (UNCTAD)", paste0(d, ": Fisher p (OR)"), paste0(fp(a$fisher_p), " (", fm(a$odds_ratio, 3), ")"), paste0(fp(b$fisher_p), " (", fm(b$odds_ratio, 3), ")")) }
cM <- rdS(M, "comparison_GN_GS.csv") %>% filter(group == "UNCTAD"); cS <- rdS(S, "comparison_GN_GS.csv") %>% filter(group == "UNCTAD")
cmpline <- function(bl, v, cj, ou = "all", lab = v, d = 3){ a <- cM %>% filter(variable == v, country_set == cj, outliers == ou); b <- cS %>% filter(variable == v, country_set == cj, outliers == ou)
  f <- function(x) paste0("GN ", fm(x$medGN, d), " | GS ", fm(x$medGS, d), "; HL ", fm(x$HL, d), " [", fm(x$HL_lo, d), ", ", fm(x$HL_hi, d), "]; p=", fp(x$p_wilcoxon), "; n ", x$nGN, "/", x$nGS)
  add(bl, paste0(lab, " (", cj, ", ", ou, ")"), f(a), f(b)) }
cmpline("bp_income", "bp_log10", "EKC_ci", lab = "log10 bp_income"); cmpline("P_time", "P_time", "EKC_ci"); cmpline("delta_pre", "delta_pre", "EKC_ci"); cmpline("delta_pre", "delta_pre", "OK")
cmpline("delta_post", "delta_post", "EKC_ci"); cmpline("delta_post", "delta_post", "EKC_ci", "without_absdelta_gt1"); cmpline("delta_post", "delta_post", "OK"); cmpline("delta_post", "delta_post", "OK", "without_absdelta_gt1")
a <- cM %>% filter(variable == "delta_post", country_set == "EKC_ci", outliers == "all"); b <- cS %>% filter(variable == "delta_post", country_set == "EKC_ci", outliers == "all")
add("delta_post", "EKC_ci: permutation p; TOST p (+-0.10 / +-0.15)", paste0(fp(a$p_perm_median), "; ", fm(a$TOST_p_m010), "/", fm(a$TOST_p_m015)), paste0(fp(b$p_perm_median), "; ", fm(b$TOST_p_m010), "/", fm(b$TOST_p_m015)))
pM <- rdS(M, "pooled_interaction_model.csv") %>% filter(group == "grp_UNCTAD", outliers == "all"); pS <- rdS(S, "pooled_interaction_model.csv") %>% filter(group == "grp_UNCTAD", outliers == "all")
pf <- function(x) paste0("GN ", fm(x$delta_post_GN), " | GS ", fm(x$delta_post_GS), "; diff ", fm(x$diff_delta_post), " [", fm(x$CI95_lo), ", ", fm(x$CI95_hi), "]; p=", fp(x$p_cluster_t)); add("delta_post", "pooled model with interaction (all OK)", pf(pM), pf(pS))
sM <- rdS(M, "second_stage.csv"); sS <- rdS(S, "second_stage.csv"); dM <- rdS(M, "second_stage_with_group_dummy.csv"); dS <- rdS(S, "second_stage_with_group_dummy.csv")
for(m in c("OLS_HC3_EKC_ci_all", "WLS_1/var_EKC_ci_all", "OLS_HC3_EKC_ci_bp>=1996", "OLS_HC3_within_Global North", "OLS_HC3_within_Global South")){ a <- sM[sM$model == m, ]; b <- sS[sS$model == m, ]
  f <- function(x) paste0("n=", x$n, "; beta ", fm(x$beta), " (SE ", fm(x$se_HC3), ")", ifelse(is.na(x$boot_beta_lo), "", paste0(" CI95 boot [", fm(x$boot_beta_lo), ", ", fm(x$boot_beta_hi), "]")), "; R2 ", fm(x$R2, 2), "; +", fm(x$pct_per_unit, 1), "%")
  add("second stage", m, f(a), f(b)) }
add("second stage", "with group dummy: beta WGI (p) ; GS effect (p)", paste0(fm(dM$est[2]), " (", fp(dM$p_HC3[2]), "); ", fm(dM$est[3]), " (", fp(dM$p_HC3[3]), ")"), paste0(fm(dS$est[2]), " (", fp(dS$p_HC3[2]), "); ", fm(dS$est[3]), " (", fp(dS$p_HC3[3]), ")"))
traj <- function(r){ r$trajectory <- ifelse(r$EKC_ci == 1, "EKC", ifelse(r$slope_pre > 0 & r$slope_post < 0, "EKC-shaped*", ifelse(r$slope_pre > 0, "Monotone increase", ifelse(r$slope_post > 0, "U-shape", "Monotone decrease")))); r }
tM <- OK(traj(rM)); tS <- OK(traj(rS)); for(g in c("Global North", "Global South")) for(k in c("EKC-shaped*", "Monotone increase", "U-shape", "Monotone decrease")) add("non-EKC (types)", paste(g, k), sum(tM$grp_UNCTAD == g & tM$trajectory == k), sum(tS$grp_UNCTAD == g & tS$trajectory == k))
T1 <- bind_rows(rows); write.csv(T1, file.path(TD, "COMPARISON_side_by_side.csv"), row.names = FALSE)
## ---------------- (2) country by country agreement ----------------
mm <- merge(OK(rM) %>% select(iso3, country, grp = grp_UNCTAD, EKC_M = EKC_ci, bp_M = bp_income, d_M = delta_post_per_2x, p_M = davies_p, b1_M = slope_pre, b2_M = slope_post, ci_M = ci_in_range), OK(rS) %>% select(iso3, EKC_S = EKC_ci, bp_S = bp_income, d_S = delta_post_per_2x, p_S = davies_p, b1_S = slope_pre, b2_S = slope_post, ci_S = ci_in_range), by = "iso3")
why <- function(p, b1, b2, ci) mapply(function(p, b1, b2, ci) { w <- c(if(!(p < .05)) paste0("Davies p=", signif(p, 2), " (>=0.05)"), if(!(b1 > 0)) paste0("slope pre<=0 (", round(b1, 2), ")"), if(!(b2 < 0)) paste0("slope post>=0 (", round(b2, 2), ")"), if(!isTRUE(ci)) "breakpoint CI outside the range"); if(length(w) == 0) "-" else paste(w, collapse = "; ") }, p, b1, b2, ci)
disc <- mm %>% filter(EKC_M != EKC_S) %>% mutate(only = ifelse(EKC_M == 1, "FAOmar only", "SAU only"), reason_in_other_series = ifelse(EKC_M == 1, why(p_S, b1_S, b2_S, ci_S), why(p_M, b1_M, b2_M, ci_M)), bp_ratio_SAU_FAOmar = bp_S/bp_M) %>% arrange(only, grp, iso3) %>%
  transmute(iso3, country = country, group = grp, only, reason_in_other_series, bp_FAOmar = round(bp_M), bp_SAU = round(bp_S), delta_post_FAOmar = round(d_M, 3), delta_post_SAU = round(d_S, 3), davies_FAOmar = signif(p_M, 2), davies_SAU = signif(p_S, 2))
write.csv(disc, file.path(TD, "COMPARISON_EKC_discordant_countries.csv"), row.names = FALSE)
corr <- bind_rows(lapply(c("Global North", "Global South", "all"), function(g){ z <- if(g == "all") mm else mm[mm$grp == g, ]; e <- z[z$EKC_M == 1 & z$EKC_S == 1, ]
  data.frame(group = g, n = nrow(z), spearman_bp = cor(z$bp_M, z$bp_S, method = "spearman"), spearman_delta_post = cor(z$d_M, z$d_S, method = "spearman"), n_both_EKC = nrow(e), spearman_bp_bothEKC = ifelse(nrow(e) > 3, cor(e$bp_M, e$bp_S, method = "spearman"), NA), spearman_delta_bothEKC = ifelse(nrow(e) > 3, cor(e$d_M, e$d_S, method = "spearman"), NA),
    median_bp_ratio = median(z$bp_S/z$bp_M), p10_ratio_bp = unname(quantile(z$bp_S/z$bp_M, .1)), p90_ratio_bp = unname(quantile(z$bp_S/z$bp_M, .9)), median_diff_delta_post = median(z$d_S - z$d_M), same_EKC_flag = sum(z$EKC_M == z$EKC_S))})); write.csv(corr, file.path(TD, "COMPARISON_correlations.csv"), row.names = FALSE)
cat("discordant:", nrow(disc), "\n"); print(table(disc$only, disc$group)); print(corr %>% mutate(across(where(is.numeric), ~signif(., 3))))
## ---------------- (3) SAU/FAO ratio of the input catch ----------------
pa <- function(s) read.csv(file.path(DIR_IN, paste0("panel_", s, ".csv"))) %>% select(iso3, year, land = landings_t, eez_km2, gdp = gdp_pc_ppp_best)
grp <- read.csv(file.path(DIR_IN, "groups_GN_GS.csv")); inp <- inner_join(pa(M), pa(S), by = c("iso3", "year"), suffix = c("_M", "_S")) %>% filter(land_M > 0, land_S > 0, !is.na(gdp_M)) %>% left_join(grp[, c("iso3", "grp_UNCTAD")], by = "iso3") %>% filter(!is.na(grp_UNCTAD)) %>% mutate(ratio = land_S/land_M, decade = paste0(floor(year/10) * 10, "s"))
q <- function(x) c(q10 = quantile(x, .1), q25 = quantile(x, .25), q50 = median(x), q75 = quantile(x, .75), q90 = quantile(x, .9))
dec <- inp %>% group_by(group = grp_UNCTAD, decade) %>% summarise(n_country_years = n(), n_countries = n_distinct(iso3), as.data.frame(t(q(ratio))), .groups = "drop"); names(dec) <- gsub("\\.[0-9]+%", "", names(dec)); write.csv(dec, file.path(TD, "COMPARISON_ratio_SAU_FAOmar_by_decade.csv"), row.names = FALSE); print(dec %>% mutate(across(where(is.numeric), ~signif(., 3))), n = 30)
## aggregate catch (ratio of sums) by group and decade, and test of trend/difference of the ratio by country
agg <- inp %>% group_by(group = grp_UNCTAD, decade) %>% summarise(ratio_of_sums = sum(land_S)/sum(land_M), .groups = "drop"); write.csv(agg, file.path(TD, "COMPARISON_ratio_of_sums_by_decade.csv"), row.names = FALSE)
cr <- inp %>% group_by(iso3, grp_UNCTAD) %>% summarise(median_ratio = median(ratio), n = n(), .groups = "drop"); wt <- wilcox.test(median_ratio ~ grp_UNCTAD, cr, exact = FALSE)
tr <- inp %>% group_by(grp_UNCTAD) %>% summarise(slope_log2_ratio_per_decade = unname(coef(lm(log2(ratio) ~ I(year/10)))[2]), .groups = "drop")
cat("median ratio by country GN vs GS:", paste(round(tapply(cr$median_ratio, cr$grp_UNCTAD, median), 3), collapse = " vs "), "; Wilcoxon p =", signif(wt$p.value, 3), "\n"); print(tr)
write.csv(data.frame(group = names(tapply(cr$median_ratio, cr$grp_UNCTAD, median)), median_of_country_ratios = as.numeric(tapply(cr$median_ratio, cr$grp_UNCTAD, median)), wilcoxon_p_GN_vs_GS = wt$p.value) %>% left_join(tr, by = c("group" = "grp_UNCTAD")), file.path(TD, "COMPARISON_ratio_by_country_and_trend.csv"), row.names = FALSE)
## countries with the largest discrepancy in mean catch (>=1950-2019) and coverage
cc <- inp %>% group_by(iso3) %>% summarise(median_ratio = median(ratio), years = n(), .groups = "drop") %>% arrange(desc(abs(log(median_ratio)))); cc$country <- nmc(cc$iso3); write.csv(head(cc, 25), file.path(TD, "COMPARISON_countries_largest_catch_discrepancy.csv"), row.names = FALSE)
cov <- read.csv(file.path(DIR_RES, "coverage_summary.csv")); write.csv(cov, file.path(TD, "COMPARISON_coverage.csv"), row.names = FALSE)
## ---------------- xlsx: new sheets ----------------
xf <- file.path(DIR_RES, "Manuscript_tables.xlsx"); wb <- if(file.exists(xf)) loadWorkbook(xf) else createWorkbook()
for(nm in c("COMPARISON_side_by_side", "COMPARISON_EKC_discordant_countries", "COMPARISON_correlations", "COMPARISON_ratio_SAU_FAOmar_by_decade", "COMPARISON_ratio_by_country_and_trend", "COMPARISON_countries_largest_catch_discrepancy")){ sn <- substr(nm, 1, 31); if(sn %in% names(wb)) removeWorksheet(wb, sn); addWorksheet(wb, sn); writeData(wb, sn, read.csv(file.path(TD, paste0(nm, ".csv")))) }
saveWorkbook(wb, xf, overwrite = TRUE)
## ---------------- (5) figure with original theme ----------------
GN <- "#0072B2"; GS <- "#D55E00"; COL <- c("Global North" = GN, "Global South" = GS)
th <- theme_classic(base_size = 11) + theme(legend.position = "none", panel.grid = element_blank(), axis.line = element_line(linewidth = 0.25), axis.ticks = element_line(linewidth = 0.25), axis.text = element_text(color = "black"), plot.margin = margin(10, 10, 10, 10))
lab <- function(l) annotate("text", x = -Inf, y = Inf, label = l, hjust = -0.4, vjust = 1.6, size = 4.2, colour = "black")
SH <- c("0" = 1, "1" = 16); mm$conc <- ifelse(mm$EKC_M == 1 | mm$EKC_S == 1, "ekc", "no"); me <- mm %>% filter(conc == "ekc") %>% mutate(both = factor(as.integer(EKC_M == 1 & EKC_S == 1)))
pA <- ggplot(me, aes(bp_M, bp_S, colour = grp, shape = both)) + geom_abline(slope = 1, intercept = 0, linetype = "dashed", colour = "grey55") + geom_point(size = 2.2, alpha = .85) + scale_colour_manual(values = COL) + scale_shape_manual(values = c(`0` = 1, `1` = 16)) +
  scale_x_log10(breaks = c(1e3, 3e3, 1e4, 3e4, 1e5), labels = dollar_format(accuracy = 1)) + scale_y_log10(breaks = c(1e3, 3e3, 1e4, 3e4, 1e5), labels = dollar_format(accuracy = 1)) + labs(x = "Breakpoint income, FAO marine (GDP pc PPP)", y = "Breakpoint income, SAU (GDP pc PPP)") + annotate("text", x = 1150, y = 1.25e5, label = "(a)", size = 4.2, colour = "black") + th
dl <- range(c(me$d_M, me$d_S))
pB <- ggplot(me, aes(d_M, d_S, colour = grp, shape = both)) + geom_abline(slope = 1, intercept = 0, linetype = "dashed", colour = "grey55") + geom_hline(yintercept = 0, linetype = "dotted") + geom_vline(xintercept = 0, linetype = "dotted") + geom_point(size = 2.2, alpha = .85) +
  scale_colour_manual(values = COL) + scale_shape_manual(values = c(`0` = 1, `1` = 16)) + scale_x_continuous(limits = dl) + scale_y_continuous(limits = dl) + labs(x = expression("Post-break decline ("*Delta["post"]*"), FAO marine"), y = expression("Post-break decline ("*Delta["post"]*"), SAU")) + lab("(b)") + th
yr <- inp %>% group_by(grp_UNCTAD, year) %>% summarise(med = median(ratio), lo = quantile(ratio, .25), hi = quantile(ratio, .75), .groups = "drop")
pC <- ggplot(yr, aes(year, med, colour = grp_UNCTAD, fill = grp_UNCTAD)) + geom_hline(yintercept = 1, linetype = "dashed", colour = "grey55") + geom_ribbon(aes(ymin = lo, ymax = hi), alpha = .12, colour = NA) + geom_line(linewidth = .8) + scale_colour_manual(values = COL) + scale_fill_manual(values = COL) +
  scale_y_log10(breaks = c(.5, 1, 2, 4, 8), labels = label_number(accuracy = 0.1)) + scale_x_continuous(breaks = seq(1950, 2010, 15)) + labs(x = "Year", y = "SAU / FAO marine landings (median, IQR)") + lab("(c)") + th
eb <- bind_rows(fM %>% filter(definition == "EKC_ci") %>% transmute(series = "FAO marine", GN = pct_GN, GS = pct_GS, nGN = paste0(GN_EKC, "/", GN_n), nGS = paste0(GS_EKC, "/", GS_n)), fS %>% filter(definition == "EKC_ci") %>% transmute(series = "SAU", GN = pct_GN, GS = pct_GS, nGN = paste0(GN_EKC, "/", GN_n), nGS = paste0(GS_EKC, "/", GS_n)))
ebl <- bind_rows(eb %>% transmute(series, group = "Global North", pct = GN, n = nGN), eb %>% transmute(series, group = "Global South", pct = GS, n = nGS)); ebl$x <- factor(paste(ifelse(ebl$group == "Global North", "GN", "GS"), ifelse(ebl$series == "SAU", "SAU", "FAO")), c("GN FAO", "GN SAU", "GS FAO", "GS SAU"))
pD <- ggplot(ebl, aes(x, pct, fill = group, alpha = series)) + geom_col(width = .7, colour = "black", linewidth = .35) + geom_text(aes(label = paste0(round(pct, 1), "%")), vjust = -.5, size = 3.4, alpha = 1) +
  scale_fill_manual(values = COL) + scale_alpha_manual(values = c("FAO marine" = .5, "SAU" = .95)) + labs(x = NULL, y = "EKC support (%)") + ylim(0, 85) + lab("(d)") + th
fig <- (pA | pB) / (pC | pD); ggsave(file.path(DIR_FIG, "Fig_comparison_FAO_SAU.png"), fig, width = 9.06, height = 8.2, units = "in", dpi = 600, bg = "white"); ggsave(file.path(DIR_FIG, "Fig_comparison_FAO_SAU.pdf"), fig, width = 9.06, height = 8.2, units = "in", device = cairo_pdf, bg = "white")
cat("comparison figure saved\n")
