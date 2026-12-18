## 25_peer_review.R
## Additional checks. No existing result changes.
## (1) Net imports over the catch of the fleet with a constant set of countries (those with FAO catch in all
##     years from 1976 to 2019). The series with all countries mixes sets: eight Global North countries (successor states of the
##     Soviet Union and of Yugoslavia) enter the statistics in 1992; taken together they are net exporters, because of the weight of Russia.
## (2) Test by country: change in net imports over the catch after the breakpoint, in the countries with EKC support, and its relation
##     with Delta post (the values by country are written by 14_trade_externalization.R).
## (3) Share of the fleets of the former Soviet Union states and of Japan in the Global North catch in EEZs of other countries.
## (4) Paired comparison fleet - fleet inside the own EEZ, restricted to the countries whose two breakpoints differ by less than 0.1 log10.
## Usage: Rscript scripts/25_peer_review.R   (after 14, 20 and 24)
args <- commandArgs(FALSE); sd0 <- dirname(sub("--file=", "", args[grep("--file=", args)])); if (length(sd0) == 0 || sd0 == "") sd0 <- "."
source(file.path(sd0, "00_config.R")); suppressMessages(library(dplyr)); DIR_T <- file.path(DIR_RES, "tables"); GG <- c("Global North", "Global South")
gr <- read.csv(file.path(DIR_IN, "groups_GN_GS.csv"))

## ---------- (1) trade: all countries and constant set ----------
w <- read.csv(file.path(DIR_IN, "trade_country_year.csv")) %>% filter(!is.na(landings_t)); Y0 <- min(w$year); Y1 <- max(w$year)
cst <- w %>% group_by(iso3) %>% summarise(n = n_distinct(year), .groups = "drop") %>% filter(n == Y1 - Y0 + 1)
annual <- function(z, lab) z %>% group_by(grp = grp_UNCTAD, year) %>% summarise(r = 100*sum(net_imp)/sum(landings_t), countries = n_distinct(iso3[landings_t > 0]), .groups = "drop") %>% mutate(country_set = lab)   # countries with positive catch in the year
AN <- bind_rows(annual(w, "all"), annual(w[w$iso3 %in% cst$iso3, ], "constant")); write.csv(AN, file.path(DIR_T, "TRADE_net_over_catch_annual_sets.csv"), row.names = FALSE)
R1 <- AN %>% group_by(country_set, grp) %>% summarise(countries_1976 = countries[year == Y0], countries_2019 = countries[year == Y1], r_1976 = r[year == Y0], r_max = max(r), year_of_max = year[which.max(r)], r_min = min(r), year_of_min = year[which.min(r)], r_2019 = r[year == Y1], .groups = "drop")
R1$enter_later <- sapply(seq_len(nrow(R1)), function(i) if (R1$country_set[i] == "all") paste(sort(setdiff(unique(w$iso3[w$grp_UNCTAD == R1$grp[i]]), cst$iso3)), collapse = " ") else "")
write.csv(R1, file.path(DIR_T, "TableS_trade_constant_set.csv"), row.names = FALSE); cat("(1) Net imports over catch (%)\n"); print(R1 %>% mutate(across(where(is.numeric), ~round(.x, 1))) %>% select(-enter_later), row.names = FALSE)

## ---------- (2) trade by country before and after the breakpoint ----------
xw <- read.csv(file.path(DIR_T, "TRADE_pre_post_breakpoint_EKC.csv")); ct <- cor.test(xw$delta_post_per_2x, xw$d_ratio, method = "spearman", exact = FALSE)
R2 <- bind_rows(lapply(GG, function(g){ z <- xw[xw$grp_UNCTAD == g, ]; data.frame(group = g, n = nrow(z), ratio_before = median(z$ratio.pre), ratio_after = median(z$ratio.post), median_change = median(z$d_ratio),
  p_paired = wilcox.test(z$ratio.post, z$ratio.pre, paired = TRUE, exact = FALSE)$p.value) }))
R2 <- bind_rows(R2, data.frame(group = "All: Spearman between the change and Delta post", n = nrow(xw), ratio_before = NA, ratio_after = NA, median_change = unname(ct$estimate), p_paired = ct$p.value))
write.csv(R2, file.path(DIR_T, "TableS_trade_by_country_breakpoint.csv"), row.names = FALSE); cat("\n(2) Net imports over catch before and after the breakpoint (countries with EKC support)\n"); print(R2 %>% mutate(across(where(is.numeric), ~signif(.x, 3))), row.names = FALSE)

## ---------- (3) fleets of the former Soviet Union and of Japan in EEZs of other countries ----------
fz <- read.csv(file.path(DIR_IN, "SAU_fleet_by_EEZ.csv")); x <- read.csv(file.path(DIR_IN, "externalization_SAU.csv")); x$grp <- gr$grp_UNCTAD[match(x$iso3, gr$iso3)]; x <- x[!is.na(x$grp) & !is.na(x$fleet_land) & !is.na(x$dom_land), ]
fz$gf <- gr$grp_UNCTAD[match(fz$fish_iso, gr$iso3)]; fz <- merge(fz, x[, c("iso3", "year")], by.x = c("fish_iso", "year"), by.y = c("iso3", "year"))      # same fleets and years as Figure 7c and 7d
SU <- c("RUS", "UKR", "EST", "LVA", "LTU")                                                                                                                  # states of the former Soviet Union in the Global North
t3 <- fz %>% filter(fish_iso != eez_iso, gf == GG[1]) %>% group_by(year) %>% summarise(GN_Mt = sum(land)/1e6, exUSSR_Mt = sum(land[fish_iso %in% SU])/1e6, Japan_Mt = sum(land[fish_iso == "JPN"])/1e6, .groups = "drop")
R3 <- t3 %>% filter(year %in% c(1971, 1975, 1978, 1990, 1992, 2019)) %>% mutate(item = as.character(year), pct_exUSSR = 100*exUSSR_Mt/GN_Mt, pct_Japan = 100*Japan_Mt/GN_Mt) %>% select(item, GN_Mt, exUSSR_Mt, Japan_Mt, pct_exUSSR, pct_Japan)
d <- t3[t3$year == 1971, -1] - t3[t3$year == 2019, -1]; R3 <- bind_rows(R3, data.frame(item = "fall 1971-2019", GN_Mt = d$GN_Mt, exUSSR_Mt = d$exUSSR_Mt, Japan_Mt = d$Japan_Mt, pct_exUSSR = 100*d$exUSSR_Mt/d$GN_Mt, pct_Japan = 100*d$Japan_Mt/d$GN_Mt))
write.csv(R3, file.path(DIR_T, "TableS_fleets_exUSSR_Japan.csv"), row.names = FALSE); cat("\n(3) Catch of Global North fleets in EEZs of other countries (Mt)\n"); print(R3 %>% mutate(across(where(is.numeric), ~round(.x, 1))), row.names = FALSE)
pn <- read.csv(file.path(DIR_RES, "FAOmar", "used_panel.csv")); pn$g <- gr$grp_UNCTAD[match(pn$iso3, gr$iso3)]; e <- pn %>% filter(g == GG[1]) %>% group_by(iso3) %>% summarise(y0 = min(year), .groups = "drop")
cat("Global North countries that enter the FAO panel in 1992:", paste(sort(e$iso3[e$y0 == 1992]), collapse = " "), "\n")

## ---------- (4) paired comparison with close breakpoints ----------
rdx <- function(s) read.csv(file.path(DIR_RES, s, "country_results.csv")) %>% filter(status == "OK", !is.na(grp_UNCTAD))
m <- inner_join(rdx("SAU") %>% select(iso3, g = grp_UNCTAD, d1 = delta_post_per_2x, b1 = bp_income), rdx("SAUeezDom") %>% select(iso3, d2 = delta_post_per_2x, b2 = bp_income), by = "iso3"); m$far <- abs(log10(m$b1) - log10(m$b2)) > 0.1
R4 <- bind_rows(lapply(GG, function(g){ z <- m[m$g == g, ]; k <- z[!z$far, ]; data.frame(group = g, n = nrow(z), different_breakpoints = sum(z$far), n_close = nrow(k), median_diff_close = median(k$d1 - k$d2),
  p_paired_close = wilcox.test(k$d1, k$d2, paired = TRUE, exact = FALSE)$p.value) }))
write.csv(R4, file.path(DIR_T, "TableS_close_breakpoints.csv"), row.names = FALSE); cat("\n(4) Fleet minus fleet inside the own EEZ, countries whose breakpoints differ by less than 0.1 log10\n"); print(R4 %>% mutate(across(where(is.numeric), ~signif(.x, 3))), row.names = FALSE)

## ---------- (5) how many countries have a significant change in slope with each test (FAO series) ----------
rf <- rdx("FAOmar"); R5 <- bind_rows(lapply(c("All", GG), function(g){ z <- if (g == "All") rf else rf[rf$grp_UNCTAD == g, ]
  data.frame(group = g, countries = nrow(z), davies_p05 = sum(z$davies_p < .05, na.rm = TRUE), adjusted_p05 = sum(z$ar_p < .05, na.rm = TRUE), EKC = sum(z$EKC_ci == 1), EKC_adjusted = sum(z$EKC_AR == 1, na.rm = TRUE),
             rho_at_bound_0.95 = sum(z$ar_rho >= .95 - 1e-9, na.rm = TRUE), median_rho = median(z$ar_rho, na.rm = TRUE)) }))
write.csv(R5, file.path(DIR_T, "TableS_slope_change_tests.csv"), row.names = FALSE); cat("\n(5) Countries with a significant change in slope (p < 0.05)\n"); print(R5 %>% mutate(across(where(is.numeric), ~round(.x, 3))), row.names = FALSE)

## ---------- (6) indicator without a model: mean intensity of the last ten years against the largest ten year moving average (FAO series, over time) ----------
## The moving average prevents a single year of high catch from defining the maximum. It uses neither income nor any test.
mm10 <- function(v) max(stats::filter(v, rep(1/10, 10), sides = 1), na.rm = TRUE)
pn <- read.csv(file.path(DIR_RES, "FAOmar", "used_panel.csv")); pn <- pn[pn$iso3 %in% rf$iso3, ]
ind <- pn %>% group_by(iso3) %>% arrange(year, .by_group = TRUE) %>% summarise(n = n(), ratio = mean(tail(intensity, 10))/mm10(intensity), year_of_max = year[which.max(intensity)], .groups = "drop")
ind <- merge(ind, rf[, c("iso3", "grp_UNCTAD", "EKC_ci")], by = "iso3"); write.csv(ind, file.path(DIR_T, "indicator_without_model_by_country.csv"), row.names = FALSE)
R6 <- bind_rows(lapply(c(2/3, 0.8), function(u){ t <- table(factor(ind$grp_UNCTAD, GG), factor(ind$ratio < u, c(TRUE, FALSE)))
  data.frame(threshold = u, GN_yes = t[1, 1], GN_n = sum(t[1, ]), GS_yes = t[2, 1], GS_n = sum(t[2, ]), fisher_p = fisher.test(t)$p.value,
             agrees_with_EKC = sum((ind$ratio < u) == (ind$EKC_ci == 1)), countries = nrow(ind)) }))
write.csv(R6, file.path(DIR_T, "TableS_indicator_without_model.csv"), row.names = FALSE); cat("\n(6) Countries whose mean intensity of the last ten years is below the threshold times the largest ten year moving average\n"); print(R6 %>% mutate(across(where(is.numeric), ~signif(.x, 3))), row.names = FALSE)
