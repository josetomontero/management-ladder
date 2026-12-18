## 15_fig_series_comparison.R: Figure 7 of the manuscript (five panels), comparison of catch series, catch outside the EEZ, its destination and trade (theme and colors of the original Fig. 5, without subtitles)
args <- commandArgs(FALSE); sd <- dirname(sub("--file=","",args[grep("--file=",args)])); if(length(sd)==0||sd=="") sd<-"."
source(file.path(sd,"00_config.R")); suppressPackageStartupMessages({library(dplyr); library(ggplot2); library(patchwork)})
cols <- c("Global North" = "#0072B2", "Global South" = "#D55E00"); al <- 0.5
th <- theme_classic() + theme(panel.grid = element_blank(), axis.text = element_text(size = 11, color = "black"), axis.title = element_text(size = 12), legend.position = "none",
                              axis.line = element_line(colour = "black", linewidth = 0.4), axis.ticks = element_line(colour = "black", linewidth = 0.4))
## panel letters inside the panel, top left corner (as in Figures 2 and 3); top = free space above the data
tgi <- function(p, l, top = NULL) { p <- p + annotate("text", x = -Inf, y = Inf, label = l, hjust = -0.25, vjust = 1.4, size = 12/.pt, colour = "black")
  if (!is.null(top)) p <- p + scale_y_continuous(expand = expansion(mult = c(0.05, top))); p }
lab <- c(FAOmar = "FAO\nfleet", SAU = "SAU\nfleet", SAUeez = "SAU in EEZ\nall fleets", SAUeezDom = "SAU in EEZ\nown fleet")
R <- bind_rows(lapply(names(lab), function(s){ d <- read.csv(file.path(DIR_RES, s, "country_results.csv")); d$src <- s; d[d$status == "OK" & !is.na(d$grp_UNCTAD), c("src","iso3","grp_UNCTAD","EKC_ci","delta_post_per_2x")] }))
R$src <- factor(R$src, names(lab)); R$grp <- factor(R$grp_UNCTAD, names(cols))
a <- R %>% group_by(src, grp) %>% summarise(pct = 100*mean(EKC_ci == 1), .groups = "drop")
pa <- ggplot(a, aes(src, pct, fill = grp)) + geom_col(position = position_dodge(.75), width = .7, alpha = al, colour = "black", linewidth = .35) + scale_fill_manual(values = cols) +
  scale_x_discrete(labels = lab) + labs(x = NULL, y = "EKC support (%)") + th + theme(legend.position = c(.82, .93), legend.title = element_blank(), legend.key.size = unit(.4, "cm"))
## (b): same countries as Table 4: countries with EKC support without the extreme values of |Delta post| (rule of the main text, Q3 + 3 x IQR per series); axis not truncated
outside <- function(d){ a <- abs(d$delta_post_per_2x[d$delta_post_per_2x < 0]); q <- quantile(a, c(.25, .75), names = FALSE); abs(d$delta_post_per_2x) > q[2] + 3*(q[2] - q[1]) }
e <- R %>% filter(EKC_ci == 1) %>% group_by(src) %>% mutate(out = outside(pick(delta_post_per_2x))) %>% ungroup()
cat("Excluded in (b):", paste(e$src[e$out], e$iso3[e$out], collapse = "; "), "\n"); e <- e %>% filter(!out)
print(e %>% group_by(src, grp) %>% summarise(n = n(), q50 = round(median(delta_post_per_2x), 3), minimum = round(min(delta_post_per_2x), 2), .groups = "drop"))
pb <- ggplot(e, aes(src, delta_post_per_2x, fill = grp)) + geom_boxplot(position = position_dodge(.75), width = .6, alpha = al, colour = "black", linewidth = .35, outlier.size = .8) +
  scale_fill_manual(values = cols) + scale_x_discrete(labels = lab) + labs(x = NULL, y = expression("Decline after the breakpoint ("*Delta["post"]*")")) + th
x <- read.csv(file.path(DIR_IN, "externalization_SAU.csv")); g <- read.csv(file.path(DIR_IN, "groups_GN_GS.csv")); x$grp <- g$grp_UNCTAD[match(x$iso3, g$iso3)]
s <- x %>% filter(!is.na(grp), !is.na(fleet_land), !is.na(dom_land)) %>% group_by(grp, year) %>% summarise(sh = 100*pmax(sum(fleet_land) - sum(dom_land), 0)/sum(fleet_land), .groups = "drop")
pc <- ggplot(s, aes(year, sh, colour = grp)) + geom_line(linewidth = .8) + scale_colour_manual(values = cols) + labs(x = "Year", y = "Fleet catch taken outside own EEZ (%)") + th
## (e): constant set of countries (FAO catch in all years from 1976 to 2019). With all countries the series mixes sets: eight Global North countries enter the statistics in 1992 (see script 25)
w0 <- read.csv(file.path(DIR_IN, "trade_country_year.csv")) %>% filter(!is.na(landings_t)); kc <- w0 %>% group_by(iso3) %>% summarise(n = n_distinct(year), .groups = "drop") %>% filter(n == max(w0$year) - min(w0$year) + 1)
w <- w0 %>% filter(iso3 %in% kc$iso3) %>% group_by(grp = grp_UNCTAD, year) %>% summarise(r = 100*sum(net_imp)/sum(landings_t), .groups = "drop")
pd <- ggplot(w, aes(year, r, colour = grp)) + geom_hline(yintercept = 0, linewidth = .3, linetype = 2) + geom_line(linewidth = .8) + scale_colour_manual(values = cols) +
  labs(x = "Year", y = "Net imports relative to fleet catch (%)") + th
## (d): destination of the catch that Global North fleets take outside their EEZ (Table S7c; file written by 24_review_sensitivities.R, which must run before)
fd <- file.path(DIR_RES, "tables", "TableS_destination_catch_outside_EEZ_annual.csv"); stopifnot(file.exists(fd))
## only Global North fleets: panel (d) splits the blue line of panel (c) by the group of the country that owns the EEZ; direct labels, no legend
z <- read.csv(fd); z <- z[z$grp == "Global North", ]
zz <- rbind(data.frame(year = z$year, dest = "GS", pct = z$pct_eez_GS), data.frame(year = z$year, dest = "GN", pct = z$pct_eez_GN)); zz$dest <- factor(zz$dest, c("GS", "GN"))
pe <- ggplot(zz, aes(year, pct, fill = dest)) + geom_area(position = "stack", colour = "black", linewidth = .3) + scale_fill_manual(values = c(GN = "#0072B2", GS = "#A6CEE3")) +
  annotate("text", x = 1986, y = 8, label = "in waters of other\nGlobal North countries", size = 9.5/.pt, colour = "white", lineheight = .9) +
  annotate("text", x = 1999, y = 24.5, label = "in waters of\nGlobal South countries", size = 9.5/.pt, colour = "black", lineheight = .9) +
  labs(x = "Year", y = "Global North fleets: catch\noutside own EEZ (%)") + th
p <- patchwork::wrap_plots(A = tgi(pa, "(a)", 0.12), B = tgi(pb, "(b)", 0.12), C = tgi(pc, "(c)"), D = tgi(pe, "(d)"), E = tgi(pd, "(e)"), design = "AAABBB\nCCDDEE") & theme(plot.margin = margin(8, 8, 8, 8))
for(dd in c("original_FAO")){ ggsave(file.path(DIR_FIG, dd, "Fig_S_series_comparison.png"), p, width = 10.5, height = 8, dpi = 600, bg = "white")
  ggsave(file.path(DIR_FIG, dd, "Fig_S_series_comparison.pdf"), p, width = 10.5, height = 8, device = grDevices::cairo_pdf, bg = "white") }
## Figure 7 of the manuscript (same figure)
for(e in c("png", "pdf")) file.copy(file.path(DIR_FIG, "original_FAO", paste0("Fig_S_series_comparison.", e)), file.path(DIR_FIG, "manuscript_6fig_FAO", paste0("Fig_7.", e)), overwrite = TRUE)
write.csv(s, file.path(DIR_RES, "tables", "EXTERNALIZATION_fleet_outside_EEZ_annual.csv"), row.names = FALSE); write.csv(w, file.path(DIR_RES, "tables", "TRADE_net_over_catch_annual.csv"), row.names = FALSE)
print(s %>% filter(year %in% c(1950, 1975, 1990, 2019)) %>% mutate(sh = round(sh, 1))); print(w %>% filter(year %in% c(1976, 1990, 2005, 2019)) %>% mutate(r = round(r, 1)))
g <- z; k <- function(v, f) g$year[f(g[[v]])]
cat(sprintf("GN fleets in EEZs of other GN countries: 1950 %.1f%%; maximum %.1f%% in %d; 1975 %.1f%%; 1978 %.1f%%; 2019 %.1f%%\n", g$pct_eez_GN[g$year == 1950], max(g$pct_eez_GN), k("pct_eez_GN", which.max), g$pct_eez_GN[g$year == 1975], g$pct_eez_GN[g$year == 1978], g$pct_eez_GN[g$year == 2019]))
cat(sprintf("GN fleets in EEZs of GS countries: 1950 %.1f%%; maximum %.1f%% in %d; 2019 %.1f%%\n", g$pct_eez_GS[g$year == 1950], max(g$pct_eez_GS), k("pct_eez_GS", which.max), g$pct_eez_GS[g$year == 2019]))
