## 24_review_sensitivities.R
## Sensitivity analyses. They do not change the
## main classification; they document how much the results depend on it.
## (1) Non-monotonic income. The regression is on income, not on time. For each country the Spearman correlation between
##     income and year and the number of times the series crosses the breakpoint income are computed. The comparison
##     of the frequency of EKC support between groups is repeated only with the countries of nearly monotonic income (rho >= 0.9).
## (2) Plateau versus decline. EKC support with a slope after the breakpoint whose 95% confidence interval excludes zero
##     (EKC_decline, computed in 02_master_reanalysis.R); the rest of the countries with EKC support are labeled as plateau.
## (3) Balanced panel. Aggregate trajectories of Figure 2 only with the countries that have catch and income in all the
##     years from 1970 to 2019 (and from 1950 to 2019), to separate the aggregate pattern from the change in panel composition.
## (4) Destination of the catch that the fleets take outside their own EEZ (Sea Around Us): EEZs of other countries of the same
##     group, EEZs of countries of the other group, and high seas (total fleet minus the catch assigned to some EEZ).
## (5) Classification of the five European countries as in the UNCTAD file used originally (Global South).
## (6) Example countries of Table 3 and of Figures 4 and S6, chosen with an explicit rule: countries with EKC support, with
##     decline after the breakpoint (95% CI of the slope below zero), without an extreme value of |Delta post|, with nearly monotonic income
##     (rho >= 0.9) and with income from the Penn World Table; in each group, the six countries at equally spaced ranks of the
##     breakpoint income (all, if there are six or fewer). If a series has fewer than six, it is completed with the countries with
##     EKC support and decline of largest rho, first those with income from the Penn World Table.
## Usage: Rscript scripts/24_review_sensitivities.R
args <- commandArgs(FALSE); sd0 <- dirname(sub("--file=", "", args[grep("--file=", args)])); if(length(sd0) == 0 || sd0 == "") sd0 <- "."
source(file.path(sd0, "00_config.R")); suppressMessages(library(dplyr))
DIR_T <- file.path(DIR_RES, "tables"); SER <- c("FAOmar", "SAU", "SAUeez", "SAUeezDom"); GG <- c("Global North", "Global South")
rd <- function(s){ d <- read.csv(file.path(DIR_RES, s, "country_results.csv")); d[d$status == "OK" & !is.na(d$grp_UNCTAD), ] }
L <- lapply(setNames(SER, SER), rd)
fis <- function(d, v = "EKC_ci", g = "grp_UNCTAD"){ t <- table(factor(d[[g]], GG), factor(d[[v]], 0:1)); data.frame(GN_yes = t[1, 2], GN_n = sum(t[1, ]), GS_yes = t[2, 2], GS_n = sum(t[2, ]),
  pct_GN = 100*t[1, 2]/sum(t[1, ]), pct_GS = 100*t[2, 2]/sum(t[2, ]), fisher_p = fisher.test(t)$p.value) }

## ---------- (1) non-monotonic income ----------
mono <- function(s){ r <- L[[s]]; u <- read.csv(file.path(DIR_RES, s, "used_panel.csv"))
  m <- u %>% arrange(iso3, year) %>% group_by(iso3) %>% summarise(rho_income_year = suppressWarnings(cor(x, year, method = "spearman")), .groups = "drop")
  cr <- sapply(r$iso3, function(i){ d <- u[u$iso3 == i, ]; d <- d[order(d$year), ]; z <- sign(d$x - log10(r$bp_income[r$iso3 == i])); z <- z[z != 0]; sum(diff(z) != 0) })
  r$breakpoint_crossings <- unname(cr[r$iso3]); merge(r, m, by = "iso3") }
M <- lapply(setNames(SER, SER), mono)
for(s in SER) write.csv(M[[s]][, c("iso3", "grp_UNCTAD", "EKC_ci", "bp_income", "bp_year", "rho_income_year", "breakpoint_crossings")], file.path(DIR_RES, s, "income_monotonicity_by_country.csv"), row.names = FALSE)
R1 <- bind_rows(lapply(SER, function(s){ d <- M[[s]]; k <- d$rho_income_year >= 0.9
  res <- function(z, nm) cbind(series = s, country_set = nm, fis(z))
  ex <- d %>% group_by(group = grp_UNCTAD) %>% summarise(n = n(), rho_below_0.9 = sum(rho_income_year < 0.9), rho_below_0.5 = sum(rho_income_year < 0.5), crosses_more_than_once = sum(breakpoint_crossings > 1),
    EKC = sum(EKC_ci), EKC_crosses_more_than_once = sum(EKC_ci == 1 & breakpoint_crossings > 1), EKC_rho_below_0.9 = sum(EKC_ci == 1 & rho_income_year < 0.9), .groups = "drop")
  attr(ex, "series") <- s; assign(paste0("EX_", s), ex, envir = globalenv())
  bind_rows(res(d, "all countries"), res(d[k, ], "nearly monotonic income (rho >= 0.9)"), res(d[!k, ], "non-monotonic income (rho < 0.9)")) }))
write.csv(R1, file.path(DIR_T, "TableS_income_monotonicity.csv"), row.names = FALSE)
EX <- bind_rows(lapply(SER, function(s) cbind(series = s, get(paste0("EX_", s))))); write.csv(EX, file.path(DIR_T, "TableS_income_monotonicity_descriptive.csv"), row.names = FALSE)
cat("\n(1) Income monotonicity\n"); print(EX[EX$series == "FAOmar", ], row.names = FALSE); print(R1 %>% mutate(across(where(is.numeric), ~signif(.x, 3))), row.names = FALSE)
d <- M$FAOmar; gs <- d[d$grp_UNCTAD == "Global South", ]; t <- table(gs$rho_income_year >= 0.9, gs$EKC_ci)
cat(sprintf("Global South (FAO): EKC support in %d of %d countries of monotonic income and in %d of %d of non-monotonic income; Fisher p = %.4f\n", t["TRUE", "1"], sum(t["TRUE", ]), t["FALSE", "1"], sum(t["FALSE", ]), fisher.test(t)$p.value))
e <- d[d$EKC_ci == 1, ]; cat("Countries with EKC support and rho < 0.5 (FAO):", paste(sprintf("%s (rho %.2f, crossings %d)", e$iso3[e$rho_income_year < 0.5], e$rho_income_year[e$rho_income_year < 0.5], e$breakpoint_crossings[e$rho_income_year < 0.5]), collapse = "; "), "\n")

## ---------- (2) plateau versus decline ----------
R2 <- bind_rows(lapply(SER, function(s){ d <- L[[s]]; e <- d[d$EKC_ci == 1, ]
  cbind(series = s, fis(d, "EKC_decline"), plateau_GN = sum(e$EKC_decline == 0 & e$grp_UNCTAD == GG[1]), plateau_GS = sum(e$EKC_decline == 0 & e$grp_UNCTAD == GG[2]),
        EKC_GN = sum(e$grp_UNCTAD == GG[1]), EKC_GS = sum(e$grp_UNCTAD == GG[2]),
        fisher_p_among_EKC = fisher.test(table(factor(e$grp_UNCTAD, GG), factor(e$EKC_decline, 0:1)))$p.value,   # decline versus plateau, only among countries with EKC support
        plateau_countries = paste(sort(e$iso3[e$EKC_decline == 0]), collapse = " ")) }))
write.csv(R2, file.path(DIR_T, "TableS_plateau_decline.csv"), row.names = FALSE)
cat("\n(2) EKC support with decline (95% CI of the slope after the breakpoint below zero)\n"); print(R2 %>% mutate(across(where(is.numeric), ~signif(.x, 3))), row.names = FALSE)
e <- L$FAOmar[L$FAOmar$EKC_ci == 1, ]; cat("FAO, countries with EKC support and Delta post between -0.05 and 0:", paste(sort(e$iso3[e$delta_post_per_2x > -0.05]), collapse = " "), "\n")

## ---------- (3) balanced panel (Figure 2) ----------
pn <- read.csv(file.path(DIR_IN, "panel_FAOmar.csv")); g <- read.csv(file.path(DIR_IN, "groups_GN_GS.csv"))
d <- merge(pn, g[, c("iso3", "grp_UNCTAD")], by = "iso3"); d <- d[!is.na(d$landings_t) & d$landings_t > 0 & !is.na(d$gdp_pc_ppp_best) & !is.na(d$eez_km2) & !is.na(d$grp_UNCTAD), ]
ag <- function(z, nm, panel) z %>% group_by(year) %>% summarise(I = sum(landings_t)/sum(eez_km2), n = n_distinct(iso3), .groups = "drop") %>%
  summarise(panel = panel, group = nm, countries = max(n), year_of_max = year[which.max(I)], I_max = max(I), I_2019 = I[year == 2019], pct_2019_of_max = 100*I[year == 2019]/max(I))
bal <- function(y0){ k <- d %>% filter(year >= y0) %>% group_by(iso3) %>% summarise(n = n_distinct(year), .groups = "drop") %>% filter(n == 2019 - y0 + 1); d[d$iso3 %in% k$iso3 & d$year >= y0, ] }
R3 <- bind_rows(lapply(list(list(d, "all countries and years"), list(d[d$year >= 1970, ], "all countries, from 1970"), list(bal(1970), "balanced 1970-2019"), list(bal(1950), "balanced 1950-2019")), function(p)
  bind_rows(ag(p[[1]], "All", p[[2]]), ag(p[[1]][p[[1]]$grp_UNCTAD == GG[1], ], GG[1], p[[2]]), ag(p[[1]][p[[1]]$grp_UNCTAD == GG[2], ], GG[2], p[[2]]))))
write.csv(R3, file.path(DIR_T, "TableS_balanced_panel.csv"), row.names = FALSE)
cat("\n(3) Balanced panel\n"); print(R3 %>% mutate(across(where(is.numeric), ~signif(.x, 3))), row.names = FALSE)
ent <- d %>% group_by(iso3) %>% summarise(y0 = min(year), .groups = "drop"); cat("First year with data (number of countries):", paste(names(table(ent$y0)), table(ent$y0), sep = ":", collapse = " "), "\n")

## ---------- (4) destination of the catch outside the own EEZ (Sea Around Us) ----------
fz <- read.csv(file.path(DIR_IN, "SAU_fleet_by_EEZ.csv")); x <- read.csv(file.path(DIR_IN, "externalization_SAU.csv"))
x$grp <- g$grp_UNCTAD[match(x$iso3, g$iso3)]; x <- x[!is.na(x$grp) & !is.na(x$fleet_land) & !is.na(x$dom_land), ]      # same countries and years as Figure 7c
fz$grp_fleet <- g$grp_UNCTAD[match(fz$fish_iso, g$iso3)]; fz$grp_eez <- g$grp_UNCTAD[match(fz$eez_iso, g$iso3)]
fz <- merge(fz, x[, c("iso3", "year")], by.x = c("fish_iso", "year"), by.y = c("iso3", "year"))                          # only fleet-years of Figure 7c
ext <- fz %>% filter(fish_iso != eez_iso) %>% group_by(grp = grp_fleet, year) %>% summarise(eez_GN = sum(land[!is.na(grp_eez) & grp_eez == GG[1]]), eez_GS = sum(land[!is.na(grp_eez) & grp_eez == GG[2]]),
  eez_without_group = sum(land[is.na(grp_eez)]), .groups = "drop")
tot <- x %>% group_by(grp, year) %>% summarise(fleet = sum(fleet_land), own_in_eez = sum(dom_land), .groups = "drop")
D4 <- merge(tot, ext, by = c("grp", "year")) %>% mutate(outside = pmax(fleet - own_in_eez, 0), high_seas = outside - eez_GN - eez_GS - eez_without_group,
  pct_outside = 100*outside/fleet, pct_eez_GN = 100*eez_GN/fleet, pct_eez_GS = 100*eez_GS/fleet, pct_eez_without_group = 100*eez_without_group/fleet, pct_high_seas = 100*high_seas/fleet)
write.csv(D4, file.path(DIR_T, "TableS_destination_catch_outside_EEZ_annual.csv"), row.names = FALSE)
R4 <- D4 %>% filter(year %in% c(1950, 1960, 1969, 1971, 1975, 1978, 1980, 1990, 2000, 2010, 2019)) %>% select(grp, year, pct_outside, pct_eez_GN, pct_eez_GS, pct_eez_without_group, pct_high_seas)
write.csv(R4, file.path(DIR_T, "TableS_destination_catch_outside_EEZ.csv"), row.names = FALSE)
cat("\n(4) Destination of the catch outside the own EEZ (% of the fleet catch)\n"); print(R4 %>% mutate(across(where(is.numeric), ~round(.x, 1))), row.names = FALSE)
cat("minimum of high_seas (t) by group; if negative, the sum by EEZ exceeds the total fleet:", paste(tapply(D4$high_seas, D4$grp, function(v) round(min(v))), collapse = " / "), "\n")

## ---------- (5) five European countries as in the classification file ----------
R5 <- bind_rows(lapply(SER, function(s) bind_rows(cbind(series = s, classification = "main (Europe in the Global North)", fis(L[[s]])),
  cbind(series = s, classification = "original file (five European countries in the Global South)", fis(L[[s]], g = "grp_UNCTAD_file")))))
write.csv(R5, file.path(DIR_T, "TableS_five_country_classification.csv"), row.names = FALSE)
cat("\n(5) Classification of the five European countries\n"); print(R5 %>% mutate(across(where(is.numeric), ~signif(.x, 3))), row.names = FALSE)

## ---------- (6) example countries (Table 3, Figures 4 and S6) ----------
fs <- read.csv(file.path(DIR_IN, "income_source_by_country.csv")); PWT <- fs$iso3[fs$income_source == "PWT 10.01"]
outside3 <- function(d){ a <- abs(d$delta_post_per_2x); q <- quantile(a, c(.25, .75), names = FALSE); d$iso3[a > q[2] + 3*(q[2] - q[1])] }
for(s in SER){ d <- M[[s]]; e <- d[d$EKC_ci == 1, ]; ex <- outside3(e); e <- e[!(e$iso3 %in% ex) & e$EKC_decline == 1, ]
  P <- bind_rows(lapply(GG, function(gr){ z <- e[e$grp_UNCTAD == gr, ]; p <- z[z$rho_income_year >= 0.9 & z$iso3 %in% PWT, ]; p <- p[order(p$bp_income), ]; n0 <- nrow(p)
    if(nrow(p) > 6) p <- p[unique(round(seq(1, nrow(p), length.out = 6))), ]
    if(nrow(p) < 6){ r <- z[!(z$iso3 %in% p$iso3), ]; r <- r[order(!(r$iso3 %in% PWT), -r$rho_income_year), ]; p <- rbind(p, head(r, 6 - nrow(p))); p <- p[order(p$bp_income), ] }
    cbind(p, eligible = n0) }))
  write.csv(P[, c("iso3", "grp_UNCTAD", "bp_income", "ci_lo", "ci_hi", "delta_post_per_2x", "pct_post_per_2x", "slope_post_lo", "slope_post_hi", "bp_year", "rho_income_year", "davies_p", "ar_p", "eligible")],
            file.path(DIR_RES, s, "examples_12_countries.csv"), row.names = FALSE)
  cat(sprintf("(6) %s: GN %s (of %d eligible) | GS %s (of %d eligible)\n", s, paste(P$iso3[P$grp_UNCTAD == GG[1]], collapse = " "), P$eligible[P$grp_UNCTAD == GG[1]][1],
              paste(P$iso3[P$grp_UNCTAD == GG[2]], collapse = " "), P$eligible[P$grp_UNCTAD == GG[2]][1])) }
## same format that 06_tables.R and 07_text_numbers.R used (fig4_values*.csv)
nmc <- function(i){ n <- countrycode::countrycode(i, "iso3c", "country.name", warn = FALSE); n[i == "TWN"] <- "Taiwan"; n }
for(s in c("FAOmar", "SAU")){ p <- read.csv(file.path(DIR_RES, s, "examples_12_countries.csv"))
  write.csv(data.frame(iso3 = p$iso3, country = nmc(p$iso3), group = p$grp_UNCTAD, bp_income = p$bp_income, delta_post_per_2x = p$delta_post_per_2x, pct_post_per_2x = p$pct_post_per_2x, davies_p = p$davies_p, ar_p = p$ar_p),
            file.path(DIR_RES, paste0("fig4_values", ifelse(s == "FAOmar", "", "_SAU"), ".csv")), row.names = FALSE) }

## ---------- (7) aggregate trajectories of Figure 2 (figures of the text, section 3.1) ----------
## Same computation as the figure (08_fig_original_2_3.R): intensity = sum of catches / sum of EEZ areas; GDP per capita =
## sum(GDP per capita x population) / sum(population); only country-years with catch, GDP per capita, population and EEZ area.
SRC0 <- Sys.getenv("SRC"); Sys.setenv(SRC = "FAOmar"); sdp <- sd0; .a <- NULL
suppressMessages(source(file.path(sd0, "08_prelude.R"))); Sys.setenv(SRC = SRC0)
m <- as.data.frame(master_all_data); m <- m[!is.na(m$landings_t) & m$landings_t > 0 & !is.na(m$gdp_pc_ppp_best) & !is.na(m$pop) & !is.na(m$eez_km2), ]
agg2 <- function(z, nm) z %>% group_by(year) %>% summarise(I = sum(landings_t)/sum(eez_km2), gdp = sum(gdp_pc_ppp_best*pop)/sum(pop), n = n_distinct(iso3), .groups = "drop") %>% mutate(group = nm)
A <- bind_rows(agg2(m, "All countries"), agg2(m[!is.na(m$gns_Global_group) & m$gns_Global_group == GG[1], ], GG[1]), agg2(m[!is.na(m$gns_Global_group) & m$gns_Global_group == GG[2], ], GG[2]))
write.csv(A, file.path(DIR_T, "Fig2_aggregate_series.csv"), row.names = FALSE)
R7 <- A %>% group_by(group) %>% summarise(I_1950 = I[year == 1950], gdp_1950 = gdp[year == 1950], n_1950 = n[year == 1950], year_of_max = year[which.max(I)], I_max = max(I), gdp_at_max = gdp[which.max(I)],
  I_2019 = I[year == 2019], pct_2019_of_max = 100*I[year == 2019]/max(I), gdp_2019 = gdp[year == 2019], n_2019 = n[year == 2019],
  plateau_since = min(year[I >= 0.9*max(I)]), plateau_gdp_min = min(gdp[I >= 0.9*max(I)]), plateau_gdp_max = max(gdp[I >= 0.9*max(I)]), .groups = "drop")
write.csv(R7, file.path(DIR_T, "Fig2_text_summary.csv"), row.names = FALSE)
cat("\n(7) Aggregate trajectories (Figure 2)\n"); print(as.data.frame(R7), digits = 4, row.names = FALSE)
cat("countries by year (all):", paste(c(1950, 1970, 1990, 2019), A$n[A$group == "All countries" & A$year %in% c(1950, 1970, 1990, 2019)], sep = "=", collapse = " "), "\n")

## ---------- (8) tables that the supplement reads and that no script regenerated ----------
## (8a) COMPARISON_4_series.csv (Table S2a): comparisons between groups without removing extreme values, four series.
cmp4 <- function(s, g = "grp_UNCTAD"){ d <- L[[s]]; d$g <- d[[g]]; e <- d[d$EKC_ci == 1, ]; f <- fis(d, "EKC_ci", g); a <- fis(d, "EKC_AR", g)
  w <- function(z, v){ x <- z[[v]][z$g == GG[1]]; y <- z[[v]][z$g == GG[2]]; t <- wilcox.test(x, y, exact = FALSE, conf.int = TRUE); c(median(x), median(y), unname(t$estimate), t$conf.int[1], t$conf.int[2], t$p.value) }
  b <- w(e, "bp_income"); p <- w(e, "P_time"); dp <- w(e, "delta_post_per_2x"); da <- w(d, "delta_post_per_2x")
  data.frame(source = c(FAOmar = "FAO fleet (flag)", SAU = "SAU fleet (flag)", SAUeez = "SAU in-EEZ, all fleets", SAUeezDom = "SAU in-EEZ, own fleet")[[s]],
    n_GN = f$GN_n, n_GS = f$GS_n, EKC_GN = f$GN_yes, EKC_GS = f$GS_yes, pct_GN = f$pct_GN, pct_GS = f$pct_GS, fisher_p = f$fisher_p, EKC_AR_GN = a$GN_yes, EKC_AR_GS = a$GS_yes, fisher_AR_p = a$fisher_p,
    rho_med = median(d$ar_rho, na.rm = TRUE), bp_GN = b[1], bp_GS = b[2], bp_HL = b[3], bp_p = b[6], Pt_GN = p[1], Pt_GS = p[2], Pt_p = p[6],
    dpost_GN = dp[1], dpost_GS = dp[2], dpost_HL = dp[3], dpost_lo = dp[4], dpost_hi = dp[5], dpost_p = dp[6], dall_GN = da[1], dall_GS = da[2], dall_HL = da[3], dall_p = da[6]) }
C4 <- bind_rows(lapply(SER, cmp4)); write.csv(C4, file.path(DIR_T, "COMPARISON_4_series.csv"), row.names = FALSE)
cat("\n(8a) Comparison of the four series, without removing extreme values\n"); print(C4 %>% mutate(across(where(is.numeric), ~signif(.x, 4))) %>% select(source, n_GN, n_GS, EKC_GN, EKC_GS, bp_GN, bp_GS, bp_HL, Pt_p, dpost_GN, dpost_GS, dpost_HL, dpost_lo, dpost_hi, dpost_p), row.names = FALSE)
## (8b) EXTERNALIZATION_by_group_decade.csv (Table S7a): millions of tonnes by decade, same countries and years as Figure 7c.
E8 <- x %>% mutate(dec = 10*(year %/% 10)) %>% group_by(grp, dec) %>% summarise(fleet = sum(fleet_land)/1e6, own_in_eez = sum(dom_land)/1e6, foreign_in_eez = sum(foreign_land, na.rm = TRUE)/1e6, terr = sum(terr_land, na.rm = TRUE)/1e6, .groups = "drop") %>%
  mutate(share_fleet_outside = pmax(fleet - own_in_eez, 0)/fleet, share_foreign_in_eez = foreign_in_eez/terr)
write.csv(E8, file.path(DIR_T, "EXTERNALIZATION_by_group_decade.csv"), row.names = FALSE)
cat("\n(8b) Fleet within and outside the own EEZ, by decade\n"); print(as.data.frame(E8) %>% mutate(across(where(is.numeric), ~signif(.x, 3))), row.names = FALSE)
## (8c) the Sea Around Us series by fleet contains only catches within EEZs: world sum of the landings assigned to
## some EEZ (files by EEZ) relative to the world landings of the file by fishing country
f8 <- file.path(DIR_T, "TableS_SAU_fleet_vs_EEZ.csv")
if(file.exists(P_SAU_CSV)){ sb <- suppressWarnings(data.table::fread(P_SAU_CSV, showProgress = FALSE, fill = TRUE)); sb <- as.data.frame(sb[tolower(sb$catch_type) == "landings" & sb$year >= YEAR_MIN & sb$year <= YEAR_MAX, ])
  a8 <- sb %>% group_by(year) %>% summarise(fleet_file_Mt = sum(tonnes, na.rm = TRUE)/1e6, .groups = "drop")
  b8 <- read.csv(file.path(DIR_IN, "SAU_fleet_by_EEZ.csv")) %>% group_by(year) %>% summarise(sum_by_EEZ_Mt = sum(land)/1e6, .groups = "drop")
  S8 <- merge(a8, b8, by = "year") %>% mutate(pct_EEZ_of_file = 100*sum_by_EEZ_Mt/fleet_file_Mt); write.csv(S8, f8, row.names = FALSE) } else S8 <- read.csv(f8)
cat(sprintf("\n(8c) Landings assigned to EEZs relative to the file by fishing country: %.1f%% to %.1f%% depending on the year\n", min(S8$pct_EEZ_of_file), max(S8$pct_EEZ_of_file)))
