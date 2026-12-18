## 22_fig6_standardized_trajectories.R: Figure 6, standardized development trajectories of the countries with EKC.
## Same design as the original (R/Fig_8FINAL.R, in 08_fig_original_8.R): axes centered on the breakpoint, dotted
## reference lines, group colors, theme_classic. A single panel with the observed data: each country is its
## annual series, joined in chronological order.
##     x = log10(GDPpc) - log10(psi)
##     y = log10(I / I_max), observed intensity relative to the observed maximum of the country: no trajectory exceeds y = 0
## Differences from the original: (1) the original used as reference the observed value interpolated at the breakpoint, so
## the years with higher intensity lay above 0; (2) it used the natural logarithm with a log10 label (here it is
## log10); (3) it highlighted 15 countries per group chosen at random (here all are drawn).
## Usage: SRC=FAOmar Rscript 22_fig6_standardized_trajectories.R   -> figures/manuscript_6fig_<FAO|SAU|SAUeez>/Fig_6.png (600 dpi) and .pdf
args <- commandArgs(FALSE); sd <- dirname(sub("--file=","",args[grep("--file=",args)])); if(length(sd)==0||sd=="") sd<-"."
source(file.path(sd,"00_config.R")); suppressPackageStartupMessages({library(dplyr); library(ggplot2)})
SRC <- Sys.getenv("SRC", "FAOmar")
r <- read.csv(file.path(DIR_RES, SRC, "country_results.csv")) %>% filter(status == "OK", EKC_ci == 1, !is.na(grp_UNCTAD))
u <- read.csv(file.path(DIR_RES, SRC, "used_panel.csv")) %>% filter(iso3 %in% r$iso3)
r$lpsi <- log10(r$bp_income)
## standardized observed data: intensity relative to the observed maximum of the country
ob <- bind_rows(lapply(seq_len(nrow(r)), function(i){ d <- u[u$iso3 == r$iso3[i], ]; d <- d[order(d$year), ]
  data.frame(iso3 = r$iso3[i], Group = r$grp_UNCTAD[i], year = d$year, x = d$x - r$lpsi[i], y = d$y - max(d$y)) }))
stopifnot(max(ob$y) == 0)
lv <- c("Global South", "Global North"); ob$Group <- factor(ob$Group, levels = lv)
custom_cols <- c("Global North" = "#0072B2", "Global South" = "#D55E00")
cat("Series", SRC, "| countries:", n_distinct(ob$iso3), "| country-years:", nrow(ob), "| y from", round(min(ob$y), 2), "to", round(max(ob$y), 2), "\n")
## summary of the observed trajectories, cited in Results: first and last year relative to the observed maximum,
## income distance of the last year and position of the observed maximum; comparison between groups with the Wilcoxon test
pc <- ob %>% group_by(iso3, Group) %>% arrange(year, .by_group = TRUE) %>%
  summarise(y_first = y[1], y_last = y[n()], x_first = x[1], x_last = x[n()], y_max = max(y), x_at_ymax = x[which.max(y)], .groups = "drop")
wp <- function(v) wilcox.test(pc[[v]] ~ pc$Group, exact = FALSE)$p.value
res <- pc %>% group_by(Group) %>% summarise(n = n(), median_y_first_year = median(y_first), median_y_last_year = median(y_last), pct_max_first_year = 100 * 10^median(y_first),
  pct_max_last_year = 100 * 10^median(y_last), median_x_last_year = median(x_last), median_x_at_max = median(x_at_ymax), max_within_0.1_of_breakpoint = sum(abs(x_at_ymax) <= 0.1), .groups = "drop") %>%
  mutate(p_y_first_year = wp("y_first"), p_y_last_year = wp("y_last"), p_x_last_year = wp("x_last"))
write.csv(res, file.path(DIR_RES, "tables", paste0("Fig6_observed_summary_", SRC, ".csv")), row.names = FALSE)
cat(sprintf("%s: n = %d | last year = %.0f%% of the observed maximum | first year = %.0f%% | observed maximum within 0.1 of the breakpoint: %d countries\n", res$Group, res$n, res$pct_max_last_year, res$pct_max_first_year, res$max_within_0.1_of_breakpoint), sep = "")
cat(sprintf("Wilcoxon between groups: last year p = %.3f | income distance of the last year p = %.3f | first year p = %.3f\n", res$p_y_last_year[1], res$p_x_last_year[1], res$p_y_first_year[1]))
p <- ggplot() +
  geom_vline(xintercept = 0, linetype = "dashed", linewidth = 0.7, color = "grey55") +
  geom_hline(yintercept = 0, linetype = "dashed", linewidth = 0.7, color = "grey55") +
  geom_path(data = ob %>% arrange(iso3, year), aes(x = x, y = y, group = iso3, color = Group), alpha = 0.40, linewidth = 0.45) +
  geom_point(data = ob, aes(x = x, y = y, color = Group), alpha = 0.30, size = 0.6) +
  scale_color_manual(values = custom_cols, name = "Global group", breaks = c("Global North", "Global South"), guide = guide_legend(override.aes = list(alpha = 0.9, linewidth = 0.8, size = 1.6))) +
  ## parentheses, slash and psi as text (not as plotmath symbols) so that they use the same light typeface as the rest
  labs(x = expression(paste("Distance to breakpoint:  log"[10], "(GDPpc / \u03C8)")), y = expression(paste("Relative fishing intensity:  log"[10], "(I / I"[max], ")"))) +
  theme_classic(base_size = 15) +
  theme(legend.position = "top", panel.grid.major = element_blank(), panel.grid.minor = element_blank(), axis.line = element_line(linewidth = 0.25),
        axis.ticks = element_line(linewidth = 0.25), axis.ticks.length = unit(4, "pt"))
OUT6 <- file.path(DIR_FIG, paste0("manuscript_6fig_", ifelse(SRC == "FAOmar", "FAO", SRC))); dir.create(OUT6, FALSE, TRUE)
ggsave(file.path(OUT6, "Fig_6.png"), p, width = 6.57, height = 5.44, units = "in", dpi = 600, bg = "white")
ggsave(file.path(OUT6, "Fig_6.pdf"), p, width = 6.57, height = 5.44, units = "in", device = grDevices::cairo_pdf, bg = "white")
