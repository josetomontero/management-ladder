## 18_fig_supp_noEKC_pages.R: supplementary figures of the countries WITHOUT EKC support, with the fitted segmented regression,
## split by trajectory type so that each panel is legible at page size.
## Same design as the original script supporting/FIgure_S3_&_S4.R (08_fig_original_supp.R): points in the color of the group,
## fitted line in the color of the trajectory type, theme_bw without grid. Changes from the original:
##   - one figure per trajectory type (the original put the 89 Global South countries on a single page);
##   - full country names (the original truncated them) and larger text;
##   - y axis in t km-2 yr-1, the unit of the manuscript (the original plotted tonnes per 1000 km2 with the label "tones/km2/yr");
##   - dotted vertical line at the income of the estimated breakpoint.
## The fitted line is rebuilt as in the original: slopes and breakpoint from country_results.csv, intercept by least squares.
## Usage: SRC=FAOmar Rscript 18_fig_supp_noEKC_pages.R   (output: figures/supplement_<FAO|SAU|...>/Fig_S3*.png, 600 dpi)
## Requested DEVIATION (2026-12-04): no bold text (labels, axis titles and legend titles in plain type).
.a <- commandArgs(FALSE); .sd <- dirname(sub("--file=","",.a[grep("--file=",.a)])); if(length(.sd)==0||.sd=="") .sd <- "."
source(file.path(.sd, "08_prelude.R"))
suppressPackageStartupMessages({library(tidyverse); library(scales)})
OUTS <- file.path(DIR_FIG, paste0("supplement_", ifelse(SRC == "FAOmar", "FAO", SRC))); dir.create(OUTS, FALSE, TRUE)
GRP_COL <- c("Global North" = "#0072B2", "Global South" = "#D55E00")
TRAJ_COLS <- c("EKC-shaped*" = "#2166ac", "Monotone increase" = "#d73027", "U-shape" = "#f4a582", "Monotone decrease" = "#4dac26")
TRAJ_ORDER <- names(TRAJ_COLS)
df <- master_all_data %>% distinct(iso3, year, .keep_all = TRUE)
seg <- segmented_results_all_countries_log_income_gdppc_ppp %>% filter(model_status == "OK", EKC_support == 0, !is.na(gns_Global_group)) %>%
  mutate(trajectory = case_when(slope_pre_per_log10 >  0 & slope_post_per_log10 <  0 ~ "EKC-shaped*", slope_pre_per_log10 >  0 & slope_post_per_log10 >= 0 ~ "Monotone increase",
                                slope_pre_per_log10 <= 0 & slope_post_per_log10 >  0 ~ "U-shape", slope_pre_per_log10 <= 0 & slope_post_per_log10 <= 0 ~ "Monotone decrease"),
         trajectory = factor(trajectory, levels = TRAJ_ORDER), yr_start = as.integer(str_sub(years_used, 1, 4)), yr_end = as.integer(str_sub(years_used, 6, 9)), bp_log = log10(bp_income)) %>%
  arrange(gns_Global_group, trajectory, country)
panel_data <- function(row){
  sub <- df %>% filter(iso3 == row$iso3, year >= row$yr_start, year <= row$yr_end) %>% dplyr::select(gdp_pc_ppp_best, landings_per_eez_km2) %>% drop_na() %>%
    filter(gdp_pc_ppp_best > 0, landings_per_eez_km2 > 0) %>% mutate(lx = log10(gdp_pc_ppp_best), ly = log10(landings_per_eez_km2))
  if(nrow(sub) < 5) return(NULL)
  b1 <- row$slope_pre_per_log10; b2 <- row$slope_post_per_log10 - b1; bp <- row$bp_log
  a <- mean(sub$ly - (b1 * sub$lx + b2 * pmax(0, sub$lx - bp))); grid <- seq(min(sub$lx), max(sub$lx), length.out = 300)
  list(pts = tibble(iso3 = row$iso3, x = 10^sub$lx, y = 10^sub$ly), fit = tibble(iso3 = row$iso3, x_fit = 10^grid, y_fit = 10^(a + b1 * grid + b2 * pmax(0, grid - bp)))) }
pd <- lapply(seq_len(nrow(seg)), function(i) panel_data(seg[i, ]))
pts_all <- bind_rows(lapply(pd, `[[`, "pts")); fit_all <- bind_rows(lapply(pd, `[[`, "fit"))
meta <- seg %>% transmute(iso3, grp = gns_Global_group, trajectory, bp_income, panel_label = str_wrap(country, 16))
make_fig <- function(isos, file, ncol = 6){
  m <- meta %>% filter(iso3 %in% isos) %>% arrange(trajectory, panel_label); lev <- m$panel_label
  P <- pts_all %>% inner_join(m, by = "iso3") %>% mutate(panel_label = factor(panel_label, lev)); Fi <- fit_all %>% inner_join(m, by = "iso3") %>% mutate(panel_label = factor(panel_label, lev))
  V <- m %>% mutate(panel_label = factor(panel_label, lev))
  p <- ggplot() + geom_vline(data = V, aes(xintercept = bp_income), linetype = 3, linewidth = 0.3, colour = "grey35") +
    geom_point(data = P, aes(x, y, fill = grp), colour = "transparent", stroke = 0, shape = 21, size = 1.6, alpha = 0.55) +
    geom_line(data = Fi, aes(x_fit, y_fit, colour = trajectory), linewidth = 1.0) +
    scale_x_log10(breaks = c(250, 500, 1000, 2500, 5000, 10000, 25000, 50000, 100000), labels = label_number(scale_cut = cut_short_scale(), accuracy = 1), guide = guide_axis(check.overlap = TRUE)) +
    scale_y_log10(labels = label_number(accuracy = 0.0001, drop0trailing = TRUE)) +
    scale_colour_manual(values = TRAJ_COLS, name = "Fitted line — trajectory type", guide = guide_legend(order = 1, title.position = "top", override.aes = list(linewidth = 1.8))) +
    scale_fill_manual(values = GRP_COL, name = "Scatter point", guide = guide_legend(order = 2, title.position = "top", override.aes = list(size = 2.5, alpha = 1))) +
    facet_wrap(~ panel_label, ncol = ncol, scales = "free") +
    labs(x = "GDP per capita, PPP (USD) — log scale", y = expression("Fishing intensity (t km"^-2*" yr"^-1*") — log scale")) +
    theme_bw(base_size = 9) + theme(panel.grid = element_blank(), panel.border = element_rect(colour = "#aaaaaa", linewidth = 0.4, fill = NA), panel.spacing = unit(0.5, "lines"),
      strip.background = element_blank(), strip.text = element_text(size = 8.5, face = "plain", lineheight = 0.9, margin = margin(b = 2, t = 2)),
      axis.text = element_text(size = 6.5, colour = "black"), axis.title = element_text(size = 10, face = "plain"), axis.ticks = element_line(linewidth = 0.2, colour = "#888888"), axis.ticks.length = unit(0.06, "cm"),
      legend.position = "bottom", legend.direction = "horizontal", legend.box = "horizontal", legend.title = element_text(size = 9, face = "plain"), legend.text = element_text(size = 9),
      legend.key.width = unit(1.2, "cm"), legend.key.height = unit(0.4, "cm"), legend.margin = margin(t = 2, b = 0), legend.background = element_blank(), plot.margin = margin(4, 6, 2, 4))
  nr <- ceiling(nrow(m) / ncol); h <- nr * 1.55 + 1.15
  ggsave(file.path(OUTS, paste0(file, ".png")), p, width = 7.5, height = h, units = "in", dpi = 600, bg = "white")
  cat(sprintf("%-28s %2d countries, %d rows, %.1f x %.1f in\n", file, nrow(m), nr, 7.5, h)); invisible(nrow(m)) }
gs <- meta %>% filter(grp == "Global South"); gn <- meta %>% filter(grp == "Global North")
inc <- gs %>% filter(trajectory == "Monotone increase") %>% arrange(panel_label); half <- ceiling(nrow(inc) / 2)
cat("Series", SRC, "| without EKC: GN", nrow(gn), "| GS", nrow(gs), "\n"); print(table(meta$grp, meta$trajectory))
make_fig(gn$iso3, "Fig_S2_noEKC_GN", ncol = 4)
if(nrow(inc) > 30){ make_fig(inc$iso3[1:half], "Fig_S3a_GS_increase_1"); make_fig(inc$iso3[(half + 1):nrow(inc)], "Fig_S3b_GS_increase_2") } else make_fig(inc$iso3, "Fig_S3a_GS_increase_1")
make_fig(gs$iso3[gs$trajectory == "U-shape"], "Fig_S3c_GS_Ushape")
make_fig(gs$iso3[gs$trajectory %in% c("EKC-shaped*", "Monotone decrease")], "Fig_S3d_GS_EKCshaped_decrease")
## list of countries by group and type (for the text and the tables of the supplement)
write.csv(seg %>% transmute(iso3, country, group = gns_Global_group, trajectory, bp_income = round(bp_income), slope_pre = round(slope_pre_per_log10, 3), slope_post = round(slope_post_per_log10, 3), davies_p = signif(davies_p, 3)),
          file.path(OUTS, "noEKC_countries_by_trajectory.csv"), row.names = FALSE)
