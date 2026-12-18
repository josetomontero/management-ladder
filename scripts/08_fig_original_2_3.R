## This file contains, unchanged, the original plotting code of R/Fig_2.R and R/Fig_1.R;
## only the DATA objects are replaced (via 08_prelude.R) and saving is switched on. Deviations: see the "DEVIATION" comments.
## Note: the series of all countries is labelled "All countries" (formerly "Global Average"): it is a ratio of sums, not an average of countries.
.a <- commandArgs(FALSE); .sd <- dirname(sub("--file=","",.a[grep("--file=",.a)])); if(length(.sd)==0||.sd=="") .sd <- "."
source(file.path(.sd, "08_prelude.R"))
.save <- function(p, name, w, h, dpi = 600){ ggplot2::ggsave(file.path(OUTDIR, paste0(name, ".png")), p, width = w, height = h, units = "in", dpi = dpi, bg = "white")
  ggplot2::ggsave(file.path(OUTDIR, paste0(name, ".pdf")), p, width = w, height = h, units = "in", device = grDevices::cairo_pdf, bg = "white"); invisible(NULL) }
## DEVIATION (c): aggregation by group as a ratio of sums (sum catch / sum EEZ ; sum GDPpc x pop / sum pop); the original code already implements it
## when the column `pop` exists (the old master lacked it -> simple mean and an artificial jump in 1969). Only country-years with pop are used.
master_all_data <- master_all_data %>% dplyr::filter(!is.na(pop), pop > 0)

## ===== ORIGINAL Fig_2.R (-> Fig. 3 of the manuscript) =====
## ============================================================
## FIG (GN/GS/Global Avg) — SAME AS FIG 1 FRAMEWORK
## ============================================================

library(dplyr)
library(ggplot2)
library(scales)
library(patchwork)
library(grid)

# ---------------------------
# 0) BASIC FIXES + SETTINGS
# ---------------------------
if ("Year" %in% names(master_all_data) && !"year" %in% names(master_all_data)) {
  master_all_data <- master_all_data %>% dplyr::rename(year = Year)
}

stopifnot(all(c("iso3","year","eez_km2","gdp_pc_ppp_best","landings_per_eez_km2","gns_Global_group") %in% names(master_all_data)))

YEAR_MIN <- 1950
YEAR_MAX <- 2019

PLOT_LOG_Y_GDP   <- TRUE
PLOT_LOG_Y_CATCH <- TRUE

B <- 1000
set.seed(1)

has_pop <- ("pop" %in% names(master_all_data)) || ("population" %in% names(master_all_data))
POP_COL <- if ("pop" %in% names(master_all_data)) "pop" else if ("population" %in% names(master_all_data)) "population" else NA_character_

first_non_na <- function(x) {
  v <- x[!is.na(x)]
  if (length(v) == 0) NA_real_ else suppressWarnings(as.numeric(v[1]))
}

eps <- 1e-6

# ---------------------------
# 1) COUNTRY-YEAR TABLE (ONE ROW PER ISO3-YEAR)
# ---------------------------
country_year <- master_all_data %>%
  filter(year >= YEAR_MIN, year <= YEAR_MAX) %>%
  group_by(iso3, year) %>%
  summarise(
    eez_km2              = first_non_na(eez_km2),
    gdp_pc_ppp_best      = first_non_na(gdp_pc_ppp_best),
    landings_per_eez_km2 = first_non_na(landings_per_eez_km2),
    gns_Global_group     = as.character(first(gns_Global_group)),
    pop = if (!is.na(POP_COL)) first_non_na(.data[[POP_COL]]) else NA_real_,
    .groups = "drop"
  ) %>%
  filter(
    !is.na(iso3), iso3 != "",
    !is.na(eez_km2), eez_km2 > 0,
    !is.na(gdp_pc_ppp_best), gdp_pc_ppp_best > 0,
    !is.na(landings_per_eez_km2),
    landings_per_eez_km2 >= 0,
    !is.na(gns_Global_group), gns_Global_group != ""
  ) %>%
  mutate(
    catch_t = landings_per_eez_km2 * eez_km2
  )

country_year_region <- country_year %>%
  filter(gns_Global_group %in% c("Global North","Global South"))

# ---------------------------
# 2) MECHANISTIC GROUP AGGREGATES
# ---------------------------
global_means <- country_year %>%
  group_by(year) %>%
  summarise(
    catch_mean = sum(catch_t, na.rm = TRUE) / sum(eez_km2, na.rm = TRUE),
    gdp_mean = {
      if (has_pop) {
        dd <- dplyr::pick(dplyr::everything())   # COMPATIBILITY dplyr>=1.1 (cur_data() deprecated/incompatible); same semantics
        dd <- dd %>% filter(!is.na(pop), pop > 0, !is.na(gdp_pc_ppp_best), gdp_pc_ppp_best > 0)
        if (nrow(dd) > 0) sum(dd$gdp_pc_ppp_best * dd$pop, na.rm = TRUE) / sum(dd$pop, na.rm = TRUE) else NA_real_
      } else {
        mean(gdp_pc_ppp_best, na.rm = TRUE)
      }
    },
    n_countries = n_distinct(iso3),
    .groups = "drop"
  ) %>%
  mutate(gns_Global_group = "All countries")

region_means <- country_year_region %>%
  group_by(year, gns_Global_group) %>%
  summarise(
    catch_mean = sum(catch_t, na.rm = TRUE) / sum(eez_km2, na.rm = TRUE),
    gdp_mean = {
      if (has_pop) {
        dd <- dplyr::pick(dplyr::everything())   # COMPATIBILITY dplyr>=1.1 (cur_data() deprecated/incompatible); same semantics
        dd <- dd %>% filter(!is.na(pop), pop > 0, !is.na(gdp_pc_ppp_best), gdp_pc_ppp_best > 0)
        if (nrow(dd) > 0) sum(dd$gdp_pc_ppp_best * dd$pop, na.rm = TRUE) / sum(dd$pop, na.rm = TRUE) else NA_real_
      } else {
        mean(gdp_pc_ppp_best, na.rm = TRUE)
      }
    },
    n_countries = n_distinct(iso3),
    .groups = "drop"
  )

combined_means <- bind_rows(global_means, region_means) %>%
  mutate(
    gns_Global_group = factor(gns_Global_group,
                              levels = c("All countries","Global North","Global South"))
  )

# ---------------------------
# 3) BOOTSTRAP CIs (within year x group)
# ---------------------------
boot_ci_year <- function(dat_year, B = 1000) {
  d <- dat_year %>%
    group_by(iso3) %>%
    summarise(
      eez_km2 = first(eez_km2),
      catch_t = sum(catch_t, na.rm = TRUE),
      gdp     = first(gdp_pc_ppp_best),
      pop     = first(pop),
      .groups = "drop"
    ) %>%
    filter(!is.na(eez_km2), eez_km2 > 0, !is.na(gdp), gdp > 0)

  if (nrow(d) < 5) {
    return(tibble(
      catch_ci_lo = NA_real_, catch_ci_hi = NA_real_,
      gdp_ci_lo   = NA_real_, gdp_ci_hi   = NA_real_
    ))
  }

  use_pop <- has_pop && all(!is.na(d$pop) & d$pop > 0)

  boot_catch <- numeric(B)
  boot_gdp   <- numeric(B)

  for (b in seq_len(B)) {
    idx <- sample.int(nrow(d), size = nrow(d), replace = TRUE)
    ds  <- d[idx, , drop = FALSE]

    boot_catch[b] <- sum(ds$catch_t, na.rm = TRUE) / sum(ds$eez_km2, na.rm = TRUE)

    if (use_pop) {
      boot_gdp[b] <- sum(ds$gdp * ds$pop, na.rm = TRUE) / sum(ds$pop, na.rm = TRUE)
    } else {
      boot_gdp[b] <- mean(ds$gdp, na.rm = TRUE)
    }
  }

  tibble(
    catch_ci_lo = as.numeric(quantile(boot_catch, 0.025, na.rm = TRUE)),
    catch_ci_hi = as.numeric(quantile(boot_catch, 0.975, na.rm = TRUE)),
    gdp_ci_lo   = as.numeric(quantile(boot_gdp,   0.025, na.rm = TRUE)),
    gdp_ci_hi   = as.numeric(quantile(boot_gdp,   0.975, na.rm = TRUE))
  )
}

cis_global <- country_year %>%
  group_by(year) %>%
  group_modify(~ boot_ci_year(.x, B = B)) %>%
  ungroup() %>%
  mutate(gns_Global_group = "All countries")

cis_region <- country_year_region %>%
  group_by(year, gns_Global_group) %>%
  group_modify(~ boot_ci_year(.x, B = B)) %>%
  ungroup()

combined_cis <- bind_rows(cis_global, cis_region) %>%
  mutate(
    gns_Global_group = factor(gns_Global_group,
                              levels = c("All countries","Global North","Global South"))
  )

combined_ts <- combined_means %>%
  left_join(combined_cis, by = c("year","gns_Global_group")) %>%
  mutate(
    # plot-safe positives
    gdp_mean_pos     = pmax(gdp_mean, eps),
    gdp_ci_lo_pos    = pmax(gdp_ci_lo, eps),
    gdp_ci_hi_pos    = pmax(gdp_ci_hi, eps),
    catch_mean_pos   = pmax(catch_mean, eps),
    catch_ci_lo_pos  = pmax(catch_ci_lo, eps),
    catch_ci_hi_pos  = pmax(catch_ci_hi, eps)
  ) %>%
  # keep only finite positives (prevents log warnings)
  filter(
    is.finite(gdp_mean_pos),  is.finite(catch_mean_pos),
    gdp_mean_pos > 0,         catch_mean_pos > 0
  )

# ---------------------------
# 4) LOG TICK FIX (1–2–5 × 10^k)
# ---------------------------
log_breaks_125 <- function(x) {
  x <- x[is.finite(x) & x > 0]
  if (!length(x)) return(NULL)
  rng <- range(x, na.rm = TRUE)
  lo <- floor(log10(rng[1]))
  hi <- ceiling(log10(rng[2]))
  br <- as.vector(outer(c(1, 2, 5), 10^(lo:hi)))
  br[br >= rng[1] & br <= rng[2]]
}

# ---------------------------
# 5) THEME + SCALES
# ---------------------------
custom_colors <- c("All countries" = "black",
                   "Global North"   = "#0072B2",
                   "Global South"   = "#D55E00")

theme_nature_L <- theme_bw(base_size = 11) +
  theme(
    panel.grid = element_blank(),
    panel.border = element_blank(),
    axis.line = element_line(color = "black", linewidth = 0.5),
    axis.ticks = element_line(color = "black", linewidth = 0.5),
    axis.ticks.length = unit(0.12, "cm"),
    axis.text = element_text(color = "black"),
    legend.position = "none",
    plot.margin = margin(10, 10, 10, 10)
  )

gdp_y_scale <- if (PLOT_LOG_Y_GDP) {
  scale_y_log10(breaks = log_breaks_125,
                labels = dollar_format(accuracy = 1),
                minor_breaks = NULL,
                expand = expansion(mult = c(0.05, 0.10)))
} else {
  scale_y_continuous(breaks = pretty_breaks(n = 5),
                     labels = dollar_format(accuracy = 1),
                     expand = expansion(mult = c(0.05, 0.10)))
}

catch_y_scale <- if (PLOT_LOG_Y_CATCH) {
  scale_y_log10(breaks = log_breaks_125,
                labels = label_number(accuracy = 0.01),
                minor_breaks = NULL,
                expand = expansion(mult = c(0.05, 0.10)))
} else {
  scale_y_continuous(breaks = pretty_breaks(n = 5),
                     labels = label_number(accuracy = 0.01),
                     expand = expansion(mult = c(0.05, 0.10)))
}

x_breaks <- c(2000, 5000, 10000, 25000, 50000)   # formerly 8000, 14000, 25000, no ticks in the Global South range

# ---------------------------
# 6) PANEL A
# ---------------------------
p_a <- ggplot(combined_ts, aes(x = year, y = gdp_mean_pos,
                               color = gns_Global_group, fill = gns_Global_group)) +
  geom_ribbon(aes(ymin = gdp_ci_lo_pos, ymax = gdp_ci_hi_pos),
              alpha = 0.12, color = NA) +
  geom_line(linewidth = 0.8) +
  scale_color_manual(values = custom_colors) +
  scale_fill_manual(values  = custom_colors) +
  annotation_custom(
    grid::textGrob("(a)",
                   x = unit(0.03, "npc"), y = unit(0.97, "npc"),
                   just = c("left", "top"),
                   gp = grid::gpar(fontsize = 12, col = "black"))
  ) +
  scale_x_continuous(breaks = seq(1950, 2020, 15),
                     expand = expansion(mult = c(0.02, 0.02))) +
  gdp_y_scale +
  labs(x = NULL, y = "GDP per capita, PPP (USD)") +
  theme_nature_L +
  theme(
    axis.text.x = element_blank(),
    legend.position = "top",            # the legend inside the panel covered the series
    legend.justification = "center",
    legend.direction = "horizontal",
    legend.margin = margin(0, 0, 0, 0),
    legend.box.margin = margin(0, 0, -6, 0),
    legend.title = element_blank(),
    legend.background = element_blank(),
    legend.key = element_blank(),
    legend.text = element_text(size = 9),
    axis.line  = element_line(linewidth = 0.25),
    axis.ticks = element_line(linewidth = 0.25)
  )

# ---------------------------
# 7) PANEL B
# ---------------------------
p_b <- ggplot(combined_ts, aes(x = year, y = catch_mean_pos,
                               color = gns_Global_group, fill = gns_Global_group)) +
  geom_ribbon(aes(ymin = catch_ci_lo_pos, ymax = catch_ci_hi_pos),
              alpha = 0.12, color = NA) +
  geom_line(linewidth = 0.8) +
  scale_color_manual(values = custom_colors) +
  scale_fill_manual(values  = custom_colors) +
  annotation_custom(
    grid::textGrob("(b)",
                   x = unit(0.03, "npc"), y = unit(0.97, "npc"),
                   just = c("left", "top"),
                   gp = grid::gpar(fontsize = 12, col = "black"))
  ) +
  scale_x_continuous(breaks = seq(1950, 2020, 15),
                     expand = expansion(mult = c(0.02, 0.02))) +
  catch_y_scale +
  labs(x = "Year",
       y = expression(atop("Fishing intensity", "(t km"^-2*" yr"^-1*")"))) +
  theme_nature_L +
  theme(
    axis.line  = element_line(linewidth = 0.25),
    axis.ticks = element_line(linewidth = 0.25)
  )

# ---------------------------
# 8) PANEL C (log–log) — FIXED LABEL POSITION + LOCKED LIMITS
# ---------------------------
x_lim <- range(combined_ts$gdp_mean_pos[is.finite(combined_ts$gdp_mean_pos) & combined_ts$gdp_mean_pos > 0], na.rm = TRUE)
y_lim <- range(combined_ts$catch_mean_pos[is.finite(combined_ts$catch_mean_pos) & combined_ts$catch_mean_pos > 0], na.rm = TRUE)

# inset (top-left) in log space
x_c <- 10^(log10(x_lim[1]) + 0.02 * (log10(x_lim[2]) - log10(x_lim[1])))
y_c <- 10^(log10(y_lim[2]) - 0.02 * (log10(y_lim[2]) - log10(y_lim[1])))

p_c <- ggplot(combined_ts, aes(x = gdp_mean_pos, y = catch_mean_pos,
                               group = gns_Global_group, color = gns_Global_group)) +
  geom_path(linewidth = 0.9, alpha = 0.9) +
  geom_point(size = 2.2, alpha = 0.9) +
  annotate("text", x = x_c, y = y_c, label = "(c)",
           hjust = 1, vjust = -2.1, size = 4, colour = "black") +
  scale_x_log10(
    limits = x_lim,
    labels = dollar_format(accuracy = 1),
    breaks = x_breaks,
    minor_breaks = NULL,
    expand = expansion(mult = c(0.05, 0.05))
  ) +
  scale_y_log10(
    limits = y_lim,
    breaks = log_breaks_125,
    labels = label_number(accuracy = 0.01),
    minor_breaks = NULL,
    expand = expansion(mult = c(0.12, 0.10))   # space below the first point for the 1950 label
  ) +
  scale_color_manual(values = custom_colors) +
  labs(
    x = expression("GDP per capita, PPP - " * log[10] * " scale"),
    y = expression("Fishing intensity (t km"^-2*" yr"^-1*") - " * log[10] * " scale")
  ) +
  theme_nature_L +
  theme(
    axis.text.x = element_text(margin = margin(t = 2)),
    axis.title.x = element_text(margin = margin(t = 8)),
    axis.line  = element_line(linewidth = 0.25),
    axis.ticks = element_line(linewidth = 0.25)
  )

# DEVIATION (a) requested by a coauthor: mark 1950 and 2019 (start and end) in panel (c), same font/text size as the original
.ends <- combined_ts %>% dplyr::filter(year %in% c(1950, 2019))
# the labels were hidden by the points; they are pushed away from all points of the trajectory
p_c <- p_c + ggrepel::geom_text_repel(data = combined_ts, aes(label = ifelse(year %in% c(1950, 2019), year, "")), size = 3, show.legend = FALSE,
                                      box.padding = 0.45, point.padding = 0.3, min.segment.length = 0.4, segment.size = 0.25, max.overlaps = Inf, max.iter = 50000, seed = 7,
                                      xlim = c(-Inf, Inf), ylim = c(-Inf, Inf)) + coord_cartesian(clip = "off")

# ---------------------------
# 9) FINAL ASSEMBLY
# ---------------------------
design <- "
  AC
  BC
"
final_fig <- (p_a + p_b + p_c) +
  plot_layout(design = design, widths = c(1, 1.2))

print(final_fig)
.save(final_fig, 'Fig_3', 9.06, 4.4, 600)

# Save figure (patchwork object) as PDF
# output_dir <- "results/"
# out_file   <- file.path(output_dir, "Fig_2.png")
# 
# dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)

# ggsave(
#   filename = out_file,
#   plot     = final_fig,
#   # device   = cairo_pdf,   # remove this line if Cairo not available
#   device   = "png",
#   width    = 9.06,
#   height   = 4.4,
#   units    = "in"
# )

# cat("Fig_2.pdf saved successfully to:\n", output_dir, "\n")
# 
# 
# cat("\nNotes:\n")
# cat("- Landing intensity = sum(landings_per_eez_km2 * eez_km2) / sum(eez_km2) per group-year.\n")
# if (has_pop) {
#   cat("- GDPpc is population-weighted mean per group-year (PPP).\n")
# } else {
#   cat("- GDPpc is unweighted mean per group-year (PPP) because pop column was not found.\n")
# }
# cat("- 95% CIs are bootstrap by resampling countries within each year (within group).\n")

## ===== ORIGINAL Fig_1.R (-> Fig. 2 of the manuscript; uses combined_ts from above) =====
## ============================================================
## FIG 1 — Global time series (GDPpc + Landing intensity) + trajectory
## - Mechanistic aggregation (NO mean of ratios):
##     * Landing intensity = sum(catch_t)/sum(eez_km2)
##     * GDPpc = pop-weighted mean if pop exists (else unweighted mean)
## - Bootstrap 95% CIs by resampling countries within each year
## - LOG y-axes in panels (a) and (b)
## - FIXED LOG TICKS (1–2–5 × 10^k) so axes don’t look “broken”
## ============================================================

library(dplyr)
library(ggplot2)
library(scales)
library(patchwork)
library(grid)

# ---------------------------
# 0) BASIC FIXES + SETTINGS
# ---------------------------
if ("Year" %in% names(master_all_data) && !"year" %in% names(master_all_data)) {
  master_all_data <- master_all_data %>% dplyr::rename(year = Year)
}

stopifnot(all(c("iso3","year","eez_km2","gdp_pc_ppp_best","landings_per_eez_km2") %in% names(master_all_data)))

YEAR_MIN <- 1950
YEAR_MAX <- 2019

# Log-scale TIME SERIES y-axes?
PLOT_LOG_Y_GDP   <- TRUE
PLOT_LOG_Y_CATCH <- TRUE

# Bootstrap reps for CI (slow if very large panel; reduce if needed)
B <- 1000
set.seed(1)

# Population column (optional)
has_pop <- ("pop" %in% names(master_all_data)) || ("population" %in% names(master_all_data))
POP_COL <- if ("pop" %in% names(master_all_data)) "pop" else if ("population" %in% names(master_all_data)) "population" else NA_character_

first_non_na <- function(x) {
  v <- x[!is.na(x)]
  if (length(v) == 0) NA_real_ else suppressWarnings(as.numeric(v[1]))
}

# Small floor to allow log scales (plotting only)
eps <- 1e-6

# ---------------------------
# 1) COUNTRY-YEAR TABLE (ONE ROW PER ISO3-YEAR)
#    Build additive pieces: catch_t, eez_km2, pop
# ---------------------------
country_year <- master_all_data %>%
  filter(year >= YEAR_MIN, year <= YEAR_MAX) %>%
  group_by(iso3, year) %>%
  summarise(
    eez_km2            = first_non_na(eez_km2),
    gdp_pc_ppp_best    = first_non_na(gdp_pc_ppp_best),
    landings_per_eez_km2 = first_non_na(landings_per_eez_km2),
    pop = if (!is.na(POP_COL)) first_non_na(.data[[POP_COL]]) else NA_real_,
    .groups = "drop"
  ) %>%
  filter(
    !is.na(iso3), iso3 != "",
    !is.na(eez_km2), eez_km2 > 0,
    !is.na(gdp_pc_ppp_best), gdp_pc_ppp_best > 0,
    !is.na(landings_per_eez_km2),
    landings_per_eez_km2 >= 0
  ) %>%
  mutate(
    catch_t = landings_per_eez_km2 * eez_km2
  )

# ---------------------------
# 2) MECHANISTIC GLOBAL AGGREGATES
#    Catch intensity: sum(catch)/sum(eez)
#    GDPpc: pop-weighted mean if pop exists, else unweighted mean
# ---------------------------
global_means <- country_year %>%
  group_by(year) %>%
  summarise(
    catch_mean = sum(catch_t, na.rm = TRUE) / sum(eez_km2, na.rm = TRUE),
    gdp_mean = {
      if (has_pop) {
        dd <- dplyr::pick(dplyr::everything())   # COMPATIBILITY dplyr>=1.1 (cur_data() deprecated/incompatible); same semantics
        dd <- dd %>% filter(!is.na(pop), pop > 0, !is.na(gdp_pc_ppp_best), gdp_pc_ppp_best > 0)
        if (nrow(dd) > 0) {
          sum(dd$gdp_pc_ppp_best * dd$pop, na.rm = TRUE) / sum(dd$pop, na.rm = TRUE)
        } else {
          NA_real_
        }
      } else {
        mean(gdp_pc_ppp_best, na.rm = TRUE)
      }
    },
    n_countries = n_distinct(iso3),
    .groups = "drop"
  )

# # ---------------------------
# # 3) BOOTSTRAP CIs (resample countries within each year)
# # ---------------------------
boot_ci_year <- function(dat_year, B = 1000) {
  d <- dat_year %>%
    group_by(iso3) %>%
    summarise(
      eez_km2 = first(eez_km2),
      catch_t = sum(catch_t, na.rm = TRUE),
      gdp     = first(gdp_pc_ppp_best),
      pop     = first(pop),
      .groups = "drop"
    ) %>%
    filter(!is.na(eez_km2), eez_km2 > 0, !is.na(gdp), gdp > 0)

  if (nrow(d) < 5) {
    return(tibble(
      catch_ci_lo = NA_real_, catch_ci_hi = NA_real_,
      gdp_ci_lo   = NA_real_, gdp_ci_hi   = NA_real_
    ))
  }

  use_pop <- has_pop && all(!is.na(d$pop) & d$pop > 0)

  boot_catch <- numeric(B)
  boot_gdp   <- numeric(B)

  for (b in seq_len(B)) {
    idx <- sample.int(nrow(d), size = nrow(d), replace = TRUE)
    ds  <- d[idx, , drop = FALSE]

    boot_catch[b] <- sum(ds$catch_t, na.rm = TRUE) / sum(ds$eez_km2, na.rm = TRUE)

    if (use_pop) {
      boot_gdp[b] <- sum(ds$gdp * ds$pop, na.rm = TRUE) / sum(ds$pop, na.rm = TRUE)
    } else {
      boot_gdp[b] <- mean(ds$gdp, na.rm = TRUE)
    }
  }

  tibble(
    catch_ci_lo = as.numeric(quantile(boot_catch, 0.025, na.rm = TRUE)),
    catch_ci_hi = as.numeric(quantile(boot_catch, 0.975, na.rm = TRUE)),
    gdp_ci_lo   = as.numeric(quantile(boot_gdp,   0.025, na.rm = TRUE)),
    gdp_ci_hi   = as.numeric(quantile(boot_gdp,   0.975, na.rm = TRUE))
  )
}

global_cis <- country_year %>%
  group_by(year) %>%
  group_modify(~ boot_ci_year(.x, B = B)) %>%
  ungroup()

global_ts <- global_means %>%
  left_join(global_cis, by = "year") %>%
  mutate(
    # plot-safe (avoid log(<=0))
    gdp_mean_pos    = pmax(gdp_mean, eps),
    gdp_ci_lo_pos   = pmax(gdp_ci_lo, eps),
    gdp_ci_hi_pos   = pmax(gdp_ci_hi, eps),
    catch_mean_pos  = pmax(catch_mean, eps),
    catch_ci_lo_pos = pmax(catch_ci_lo, eps),
    catch_ci_hi_pos = pmax(catch_ci_hi, eps)
  )

# ---------------------------
# 4) LOG TICK FIX (1–2–5 × 10^k) so axis doesn’t look “broken”
# ---------------------------
log_breaks_125 <- function(x) {
  x <- x[is.finite(x) & x > 0]
  if (!length(x)) return(NULL)
  rng <- range(x, na.rm = TRUE)
  lo <- floor(log10(rng[1]))
  hi <- ceiling(log10(rng[2]))
  br <- as.vector(outer(c(1, 2, 5), 10^(lo:hi)))
  br[br >= rng[1] & br <= rng[2]]
}

# ---------------------------
# 5) THEME (Nature-like)
# ---------------------------
theme_nature_L <- theme_bw(base_size = 11) +
  theme(
    panel.grid = element_blank(),
    panel.border = element_blank(),
    axis.line = element_line(color = "black", linewidth = 0.5),
    axis.ticks = element_line(color = "black", linewidth = 0.5),
    axis.ticks.length = unit(0.12, "cm"),
    axis.text = element_text(color = "black"),
    legend.position = "none",
    plot.margin = margin(10, 10, 10, 10)
  )

# GDP y-scale
gdp_y_scale <- if (PLOT_LOG_Y_GDP) {
  scale_y_log10(
    breaks = log_breaks_125,
    labels = dollar_format(accuracy = 1),
    minor_breaks = NULL,
    expand = expansion(mult = c(0.05, 0.10))
  )
} else {
  scale_y_continuous(
    breaks = pretty_breaks(n = 5),
    labels = dollar_format(accuracy = 1),
    expand = expansion(mult = c(0.05, 0.10))
  )
}

# Catch y-scale
catch_y_scale <- if (PLOT_LOG_Y_CATCH) {
  scale_y_log10(
    breaks = log_breaks_125,
    labels = label_number(accuracy = 0.01),
    minor_breaks = NULL,
    expand = expansion(mult = c(0.05, 0.10))
  )
} else {
  scale_y_continuous(
    breaks = pretty_breaks(n = 5),
    labels = label_number(accuracy = 0.01),
    expand = expansion(mult = c(0.05, 0.10))
  )
}

# X breaks for trajectory panel (c)
x_breaks <- c(2000, 5000, 10000, 25000, 50000)   # formerly 8000, 14000, 25000, no ticks in the Global South range

# ---------------------------
# 6) PANEL A: GDP time series + 95% bootstrap CI
# ---------------------------
p_a <- ggplot(global_ts, aes(x = year, y = gdp_mean_pos)) +
  geom_ribbon(aes(ymin = gdp_ci_lo_pos, ymax = gdp_ci_hi_pos), fill = "#D55E00", alpha = 0.2) +
  geom_line(color = "#D55E00", linewidth = 0.7) +
  annotation_custom(
    grid::textGrob("(a)",
                   x = unit(0.03, "npc"), y = unit(0.97, "npc"),
                   just = c("left", "top"),
                   gp = grid::gpar(fontsize = 12, col = "black")
    )
  ) +
  scale_x_continuous(breaks = seq(1950, 2020, 15), expand = expansion(mult = c(0.02, 0.02))) +
  gdp_y_scale +
  labs(x = NULL, y = "GDP per capita, PPP (USD)") +
  theme_nature_L +
  theme(axis.text.x = element_blank(),
        axis.line = element_line(linewidth = 0.25),
        axis.ticks = element_line(linewidth = 0.25))

# ---------------------------
# 7) PANEL B: Landing intensity time series + 95% bootstrap CI
# ---------------------------
p_b <- ggplot(global_ts, aes(x = year, y = catch_mean_pos)) +
  geom_ribbon(aes(ymin = catch_ci_lo_pos, ymax = catch_ci_hi_pos), fill = "#0072B2", alpha = 0.2) +
  geom_line(color = "#0072B2", linewidth = 0.7) +
  annotation_custom(
    grid::textGrob("(b)",
                   x = unit(0.03, "npc"), y = unit(0.97, "npc"),
                   just = c("left", "top"),
                   gp = grid::gpar(fontsize = 12, col = "black")
    )
  ) +
  scale_x_continuous(breaks = seq(1950, 2020, 15), expand = expansion(mult = c(0.02, 0.02))) +
  catch_y_scale +
  labs(x = "Year",
       y = expression(atop("Fishing intensity", "(t km"^-2*" yr"^-1*")"))) +
  theme_nature_L +
  theme(axis.line = element_line(linewidth = 0.25),
        axis.ticks = element_line(linewidth = 0.25))

# ---------------------------
# 8) PANEL C: Trajectory (log-x; y on same numeric scale as panel b)
#     If you want log-y here too, swap scale_y_continuous -> scale_y_log10.
# ---------------------------
# --- define fixed axis limits (won’t change when you add the label) ---
x_lim <- range(combined_ts$gdp_mean_pos,   na.rm = TRUE)
y_lim <- range(combined_ts$catch_mean_pos, na.rm = TRUE)

# --- helper: put a point "inset" from top-left in log space ---
x_c <- 10^(log10(x_lim[1]) + 0.02 * (log10(x_lim[2]) - log10(x_lim[1])))  # 2% from left
y_c <- 10^(log10(y_lim[2]) - 0.02 * (log10(y_lim[2]) - log10(y_lim[1])))  # 


p_c <- ggplot(global_ts, aes(x = gdp_mean_pos, y = catch_mean_pos)) +
  geom_path(color = "grey75", linewidth = 0.5, alpha = 0.5) +
  geom_point(aes(color = year), size = 2.5) +
  annotate(
    "text",
    x = min(combined_ts$gdp_mean_pos, na.rm = TRUE) * 1.07,
    y = max(combined_ts$catch_mean_pos, na.rm = TRUE) / 1.02,
    label = "(c)",
    hjust = 0.1, vjust = -1.5,
    size = 4, colour = "black"
  ) +
  scale_x_log10(
    labels = dollar_format(accuracy = 1),
    breaks = x_breaks,
    expand = expansion(mult = c(0.02, 0.02))
  ) +
  # keep y on the same scale as panel (b)
  scale_y_log10(
    breaks = scales::log_breaks(n = 6),   # try 6; if still sparse use 8
    labels = label_number(accuracy = 0.01),
    minor_breaks = NULL,
    expand = expansion(mult = c(0.05, 0.10))
  ) +
  scale_color_viridis_c(
    option = "plasma",
    name = "Year",
    breaks = c(1950, 1985, 2019),
    limits = c(1950, 2019),
    guide = guide_colorbar(
      title.position = "top",
      title.hjust = 0.5,
      label.position = "bottom",
      barwidth = unit(4, "cm"),
      barheight = unit(0.3, "cm"),
      frame.colour = "black",
      ticks.colour = "black"
    )
  ) +
  labs(
    x = expression("GDP per capita, PPP \u2013 " * log[10] * " scale"),
    y = expression("Fishing intensity (t km"^-2*" yr"^-1*") \u2013 " * log[10] * " scale")
  ) +
  theme_nature_L +
  theme(
    legend.position = c(0.70, 0.15),
    legend.direction = "horizontal",
    legend.background = element_blank(),
    axis.text.x = element_text(margin = margin(t = 2)),
    axis.title.x = element_text(margin = margin(t = 8)),
    axis.line = element_line(linewidth = 0.25),
    axis.ticks = element_line(linewidth = 0.25)
  )

# ---------------------------
# 9) FINAL ASSEMBLY
# ---------------------------
design <- "
  AC
  BC
"
final_fig <- (p_a + p_b + p_c) +
  plot_layout(design = design, widths = c(1, 1.2))

print(final_fig)
.save(final_fig, 'Fig_2', 9.06, 4.4, 600)

# Save figure (patchwork object) as PDF
# output_dir <- "results/"
# out_file   <- file.path(output_dir, "Fig_1.png")
# 
# dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
# 
# ggsave(
#   filename = out_file,
#   plot     = final_fig,
#   # device   = cairo_pdf,   # remove this line if Cairo not available
#   device   = "png",
#   width    = 9.06,
#   height   = 4.4,
#   units    = "in"
# )


cat("\nNotes:\n")
cat("- Landing intensity = sum(landings_per_eez_km2 * eez_km2) / sum(eez_km2) per year.\n")
if (has_pop) {
  cat("- GDPpc is population-weighted mean per year (PPP).\n")
} else {
  cat("- GDPpc is unweighted mean per year (PPP) because pop column was not found.\n")
}
cat("- 95% CIs are bootstrap by resampling countries within each year.\n")