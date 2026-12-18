## This file contains, as is, the original plotting code of Fig_S_all_trajectories.R, FIgure_S3_&_S4.R, Figure_6_unscaled.R.
## Only the DATA objects are replaced (via 08_prelude.R) and saving is switched on. Deviations: see the "DEVIATION" comments.
## DEVIATION requested (2026-12-04): no bold text (labels, axis titles and legend titles in regular type).
.a <- commandArgs(FALSE); .sd <- dirname(sub("--file=","",.a[grep("--file=",.a)])); if(length(.sd)==0||.sd=="") .sd <- "."
source(file.path(.sd, "08_prelude.R"))
.save <- function(p, name, w, h, dpi = 600){ ggplot2::ggsave(file.path(OUTDIR, paste0(name, ".png")), p, width = w, height = h, units = "in", dpi = dpi, bg = "white")
  ggplot2::ggsave(file.path(OUTDIR, paste0(name, ".pdf")), p, width = w, height = h, units = "in", device = grDevices::cairo_pdf, bg = "white"); invisible(NULL) }
## ===== ORIGINAL R/Fig_S_all_trajectories.R =====
## ============================================================
## ALL EKC-supported countries: GRID of panels (LOG-LOG)
## - GN panels first (top block), GS panels after (bottom block)
## - Within each group: order by BP (ascending)
## - SAME x-axis scale across ALL panels (comparable slopes)
## - 3 x ticks only (rounded), same across panels
## - x-axis numbers ONLY on bottom row (determined from ncol)
## - GN dots #0072B2 ; GS dots #D55E00
## - fit line black + grey CI ribbon
## - BP label on top: "BP – number" (plain) + y headroom
## - BP TEXT centered in each panel (visual center of global xlim in log space)
## - figure-level legend-like labels at TOP:
##     ● Global North   ● Global South
## - global axis titles once (cowplot)
## ============================================================

# graphics.off()

suppressPackageStartupMessages({
  library(dplyr)
  library(tibble)
  library(ggplot2)
  library(segmented)
  library(scales)
  library(readr)
  library(purrr)
  library(grid)
  library(MASS)
})

if (!requireNamespace("patchwork", quietly = TRUE)) install.packages("patchwork")
if (!requireNamespace("cowplot",   quietly = TRUE)) install.packages("cowplot")
suppressPackageStartupMessages({
  library(patchwork)
  library(cowplot)
})

stopifnot(exists("master_all_data"))

## ---- inputs ----
seg_path <- NA_character_   # not used: the data objects come from 08_prelude.R

INCOME_VAR <- "gdp_pc_ppp_best"
Y_VAR      <- "landings_per_eez_km2"

## ---- layout ----
N_COL    <- 6
LEG_DOWN <- 0.015

need_cols <- c("iso3", "year", "gns_Global_group", INCOME_VAR, Y_VAR)
miss <- setdiff(need_cols, names(master_all_data))
if (length(miss) > 0) stop("master_all_data missing columns: ", paste(miss, collapse = ", "))

has_country <- "country" %in% names(master_all_data)

first_non_na_chr <- function(x) {
  v <- x[!is.na(x) & as.character(x) != ""]
  if (length(v) == 0) NA_character_ else as.character(v[1])
}

nice3_global_breaks <- function(xlim) {
  stopifnot(length(xlim) == 2, all(is.finite(xlim)), all(xlim > 0))
  raw <- 10^seq(log10(xlim[1]), log10(xlim[2]), length.out = 3)
  br  <- signif(raw, digits = 2)
  br  <- sort(unique(br))
  if (length(br) < 3) {
    br <- signif(raw, digits = 3)
    br <- sort(unique(br))
  }
  if (length(br) != 3) br <- raw
  br
}

three_ticks_y <- function(ylim) {
  stopifnot(length(ylim) == 2, all(is.finite(ylim)), all(ylim > 0))
  10^seq(log10(ylim[1]), log10(ylim[2]), length.out = 3)
}

dot_grob <- function(col, cex = 0.75) {
  grid::pointsGrob(
    x    = grid::unit(0.5, "npc"),
    y    = grid::unit(0.5, "npc"),
    pch  = 16,
    size = grid::unit(cex, "char"),
    gp   = grid::gpar(col = col)
  )
}

## ============================================================
## 1) Load EKC table (EKC_supported only) + join Global group
## ============================================================
seg_tbl <- segmented_results_all_countries_log_income_gdppc_ppp

req_seg <- c("iso3", "model_status", "EKC_support")
miss_seg <- setdiff(req_seg, names(seg_tbl))
if (length(miss_seg) > 0) stop("seg_path table missing: ", paste(miss_seg, collapse = ", "))

ekc_iso <- seg_tbl %>%
  filter(model_status == "OK", EKC_support == 1, !is.na(iso3), iso3 != "") %>%
  distinct(iso3) %>%
  inner_join(master_all_data %>% distinct(iso3, gns_Global_group), by = "iso3") %>%
  filter(!is.na(gns_Global_group),
         gns_Global_group %in% c("Global North", "Global South"))

all_iso <- ekc_iso$iso3 %>% unique()
if (length(all_iso) == 0) stop("No EKC-supported countries found.")

## ============================================================
## 2) Build clean country-year data (ONE row per iso3-year)
## ============================================================
dat <- master_all_data %>%
  filter(iso3 %in% all_iso) %>%
  group_by(iso3, year) %>%
  summarise(
    gns_Global_group = dplyr::first(gns_Global_group),
    country = if (has_country) first_non_na_chr(country) else NA_character_,
    gdp = suppressWarnings(as.numeric(dplyr::first(.data[[INCOME_VAR]]))),
    y   = suppressWarnings(as.numeric(dplyr::first(.data[[Y_VAR]]))),
    .groups = "drop"
  ) %>%
  mutate(
    country = if_else(is.na(country) | country == "", iso3, country),
    gdp     = as.numeric(gdp),
    y       = as.numeric(y)
  ) %>%
  filter(!is.na(year), !is.na(gdp), gdp > 0, !is.na(y), y > 0) %>%
  mutate(
    log10_gdp = log10(gdp),
    log10_y   = log10(y)
  ) %>%
  arrange(iso3, log10_gdp)

## ── Country name fixes ────────────────────────────────────────────────────────
## Sanitise invalid UTF-8 in both dat and seg_tbl before any string ops
dat <- dat %>%
  dplyr::mutate(country = iconv(country, from = "", to = "UTF-8", sub = ""))

seg_tbl <- seg_tbl %>%
  dplyr::mutate(country = iconv(country, from = "", to = "UTF-8", sub = ""))

## Build a clean name lookup from seg_tbl
name_lookup <- seg_tbl %>%
  dplyr::filter(!is.na(country), nchar(trimws(country)) > 0, country != iso3) %>%
  dplyr::distinct(iso3, country) %>%
  dplyr::group_by(iso3) %>%
  dplyr::slice(1) %>%
  dplyr::ungroup()

## Apply: replace any blank / iso3-as-name with the lookup value
dat <- dat %>%
  dplyr::left_join(name_lookup, by = "iso3", suffix = c("", "_lkp")) %>%
  dplyr::mutate(
    country = dplyr::if_else(
      is.na(country) | trimws(country) == "" | country == iso3,
      dplyr::coalesce(country_lkp, iso3),
      country
    )
  ) %>%
  dplyr::select(-country_lkp)

## Hard overrides for known display-name preferences
name_fixes <- tibble::tribble(
  ~iso3,   ~country,
  "KOR",   "South Korea",
  "KEN",   "Kenya",
  "VUT",   "Vanuatu",
  "CIV",   "Cote d'Ivoire"
)

dat <- dat %>%
  dplyr::left_join(name_fixes, by = "iso3", suffix = c("", "_fix")) %>%
  dplyr::mutate(
    country = dplyr::if_else(!is.na(country_fix), country_fix, country)
  ) %>%
  dplyr::select(-country_fix)
## ─────────────────────────────────────────────────────────────────────────────

## ============================================================
## 3) Fit segmented per iso3 + predictions + CI (on log10_y)
## ============================================================
fit_one_iso <- function(df_iso, n_grid = 160, n_sim = 1500) {
  ISO <- df_iso$iso3[1]
  CN  <- df_iso$country[1]
  GG  <- df_iso$gns_Global_group[1]
  
  if (nrow(df_iso) < 12) {
    return(list(ok = FALSE, iso3 = ISO, country = CN, group = GG,
                pred = tibble(), bp = NA_real_, bp_log = NA_real_))
  }
  
  m0   <- stats::lm(log10_y ~ log10_gdp, data = df_iso)
  psi0 <- stats::median(df_iso$log10_gdp, na.rm = TRUE)
  
  mseg <- tryCatch(
    segmented::segmented(m0, seg.Z = ~ log10_gdp, npsi = 1, psi = psi0),
    error = function(e) NULL
  )
  if (is.null(mseg)) {
    return(list(ok = FALSE, iso3 = ISO, country = CN, group = GG,
                pred = tibble(), bp = NA_real_, bp_log = NA_real_))
  }
  
  bp_log <- as.numeric(mseg$psi[, "Est."])[1]
  bp_gdp <- 10^bp_log
  
  gdp_grid <- 10^seq(
    log10(min(df_iso$gdp, na.rm = TRUE)),
    log10(max(df_iso$gdp, na.rm = TRUE)),
    length.out = n_grid
  )
  x_grid <- log10(gdp_grid)
  hinge  <- pmax(0, x_grid - bp_log)
  
  b       <- stats::coef(mseg)
  V       <- stats::vcov(mseg)
  b0_name <- "(Intercept)"
  b1_name <- "log10_gdp"
  b2_name <- names(b)[grepl("^U1\\.", names(b))]
  
  sims <- tryCatch(MASS::mvrnorm(n = n_sim, mu = b, Sigma = V),
                   error = function(e) NULL)
  if (is.null(sims) || length(b2_name) != 1L) {
    return(list(ok = FALSE, iso3 = ISO, country = CN, group = GG,
                pred = tibble(), bp = bp_gdp, bp_log = bp_log))
  }
  if (is.vector(sims)) sims <- matrix(sims, nrow = 1)
  
  b0s <- sims[, b0_name]
  b1s <- sims[, b1_name]
  b2s <- sims[, b2_name]
  
  ysim_log <- outer(b0s, rep(1, length(x_grid))) +
    outer(b1s, x_grid) +
    outer(b2s, hinge)
  
  fit_log <- tryCatch(
    as.numeric(predict(mseg, newdata = data.frame(log10_gdp = x_grid))),
    error = function(e) as.numeric(b[b0_name] + b[b1_name] * x_grid +
                                     b[b2_name] * hinge)
  )
  
  lwr_log <- apply(ysim_log, 2, quantile, probs = 0.025,
                   na.rm = TRUE, names = FALSE)
  upr_log <- apply(ysim_log, 2, quantile, probs = 0.975,
                   na.rm = TRUE, names = FALSE)
  
  pred <- tibble(
    iso3    = ISO,
    country = CN,
    group   = GG,
    gdp     = gdp_grid,
    yhat    = 10^fit_log,
    lwr     = 10^lwr_log,
    upr     = 10^upr_log,
    bp      = bp_gdp
  ) %>%
    filter(is.finite(yhat), is.finite(lwr), is.finite(upr),
           yhat > 0, lwr > 0, upr > 0)
  
  list(ok = TRUE, iso3 = ISO, country = CN, group = GG,
       pred = pred, bp = bp_gdp, bp_log = bp_log)
}

fits <- dat %>%
  group_by(iso3) %>%
  group_split() %>%
  map(fit_one_iso)

fit_df <- tibble(
  iso3    = map_chr(fits, "iso3"),
  country = map_chr(fits, "country"),
  group   = map_chr(fits, "group"),
  ok      = map_lgl(fits, "ok"),
  bp      = map_dbl(fits, "bp")
)

fit_df_ok <- fit_df %>% filter(ok, is.finite(bp))
if (nrow(fit_df_ok) == 0) stop("No EKC-supported countries could be fit with segmented.")

pred_all <- bind_rows(map(fits, "pred"))

## ============================================================
## 4) ORDER: GN block first, GS block second; within each by BP
## ============================================================
ord_gn <- fit_df_ok %>% filter(group == "Global North") %>%
  arrange(bp) %>% pull(iso3) %>% as.character()
ord_gs <- fit_df_ok %>% filter(group == "Global South") %>%
  arrange(bp) %>% pull(iso3) %>% as.character()
ord <- c(ord_gn, ord_gs)

## ============================================================
## 5) GLOBAL x-axis scale (same limits, same 3 breaks)
## ============================================================
dat_ok        <- dat %>% filter(iso3 %in% ord)
global_xlim   <- range(dat_ok$gdp, na.rm = TRUE)
global_xbreak <- nice3_global_breaks(global_xlim)
x_center      <- 10^mean(log10(global_xlim))

## ============================================================
## 6) Plot function: SAME xlim + SAME breaks for all panels
## ============================================================
make_one_plot <- function(ISO, show_x_labels = TRUE) {
  df_iso <- dat_ok %>% filter(iso3 == ISO)
  fit_i  <- fits[[ which(map_chr(fits, "iso3") == ISO)[1] ]]
  stopifnot(isTRUE(fit_i$ok))
  
  bp     <- fit_i$bp
  pred_i <- pred_all %>% filter(iso3 == ISO)
  
  y_top    <- max(df_iso$y, na.rm = TRUE) * 2.2
  y_breaks <- three_ticks_y(c(min(df_iso$y, na.rm = TRUE), y_top))
  
  dot_col <- if (df_iso$gns_Global_group[1] == "Global North") "#0072B2" else "#D55E00"
  
  p <- ggplot() +
    geom_blank(data = tibble(gdp = global_xlim[2], y = y_top),
               aes(gdp, y)) +
    geom_point(data = df_iso, aes(x = gdp, y = y),
               size = 1.6, alpha = 0.75, color = dot_col) +
    geom_ribbon(data = pred_i,
                aes(x = gdp, ymin = lwr, ymax = upr),
                fill = "grey70", alpha = 0.45, color = NA) +
    geom_line(data = pred_i, aes(x = gdp, y = yhat),
              linewidth = 0.70, color = "black") +
    geom_vline(xintercept = bp, linetype = "dotted",
               linewidth = 0.35, color = "black") +
    geom_text(
      data = tibble(
        x_lab = x_center,
        y_lab = y_top,
        lab   = paste0("BP \u2013 ", format(round(bp, 0), big.mark = ","))
      ),
      aes(x = x_lab, y = y_lab, label = lab),
      inherit.aes = FALSE,
      hjust = 0.5, vjust = 1.15, size = 3.0, fontface = "plain"
    ) +
    coord_cartesian(xlim = global_xlim, clip = "off") +
    scale_x_log10(
      limits       = global_xlim,
      breaks       = global_xbreak,
      labels       = scales::comma,
      minor_breaks = NULL
    ) +
    scale_y_log10(
      breaks       = y_breaks,
      labels       = scales::comma,
      minor_breaks = NULL
    ) +
    labs(title = unique(df_iso$country)[1], x = NULL, y = NULL) +
    theme_bw(base_size = 8) +
    theme(
      panel.grid = element_blank(),
      plot.title = element_text(size = 9, face = "plain", hjust = 0.5),
      axis.text  = element_text(size = 7)
    )
  
  if (!isTRUE(show_x_labels)) {
    p <- p + theme(axis.text.x = element_blank())
  }
  
  p
}

## ============================================================
## 7) Decide which panels are in bottom row (for x labels)
## ============================================================
n_panels  <- length(ord)
n_rows    <- ceiling(n_panels / N_COL)
bottom_idx <- ((n_rows - 1) * N_COL + 1):(n_rows * N_COL)
bottom_idx <- bottom_idx[bottom_idx <= n_panels]

show_vec            <- rep(FALSE, n_panels)
show_vec[bottom_idx] <- TRUE

plots <- purrr::map2(ord, show_vec, make_one_plot)

grid_plot <- patchwork::wrap_plots(plots, ncol = N_COL) +
  patchwork::plot_annotation(
    theme = ggplot2::theme(
      plot.margin = ggplot2::margin(t = 22, r = 10, b = 26, l = 14)
    )
  )

## ============================================================
## 8) Compose final figure: TOP labels + plot + global axis titles
## ============================================================
final_plot <- cowplot::ggdraw(grid_plot) +
  
  cowplot::draw_grob(dot_grob("#0072B2", cex = 0.75),
                     x = 0.34, y = 0.986 - LEG_DOWN,
                     width = 0.010, height = 0.010) +
  cowplot::draw_label("Global North",
                      x = 0.355, y = 0.993 - LEG_DOWN,
                      hjust = 0, vjust = 0.5, size = 10, fontface = "plain") +
  
  cowplot::draw_grob(dot_grob("#D55E00", cex = 0.75),
                     x = 0.58, y = 0.986 - LEG_DOWN,
                     width = 0.010, height = 0.010) +
  cowplot::draw_label("Global South",
                      x = 0.595, y = 0.993 - LEG_DOWN,
                      hjust = 0, vjust = 0.5, size = 10, fontface = "plain") +
  
  cowplot::draw_label("GDP per capita, PPP (USD) \u2014 log scale",
                      x = 0.5, y = 0.018, hjust = 0.5, size = 12) +
  cowplot::draw_label(
    expression(paste("Fishing intensity (t/km"^2, "/yr) \u2014 log scale")),
    x = 0.02, y = 0.5, angle = 90, vjust = 0.5, size = 12
  )

print(final_plot)

cat("\nPanels:", n_panels, " | N_COL:", N_COL, " | rows:", n_rows, "\n")
cat("Bottom-row panels (x labels shown):", paste(bottom_idx, collapse = ", "), "\n")
cat("GLOBAL xlim:", paste(round(global_xlim, 3), collapse = " to "), "\n")
cat("GLOBAL x breaks:",
    paste(format(round(global_xbreak, 0), big.mark = ","), collapse = ", "), "\n")
cat("\nGN (ordered by BP):", length(ord_gn), "countries\n")
cat("GS (ordered by BP):", length(ord_gs), "countries\n")

ggsave(
  filename = file.path(OUTDIR, "Fig_S_all_trajectories.png"),
  plot     = final_plot,
  width    = 8.65,
  height   = 10.16,
  units    = "in",
  dpi      = 600
)

ggsave(file.path(OUTDIR, "Fig_S_all_trajectories.pdf"), plot = final_plot, width = 8.65, height = 10.16, units = "in", device = grDevices::cairo_pdf, bg = "white")


## ===== ORIGINAL supporting/FIgure_S3_&_S4.R =====
library(tidyverse)
library(ggplot2)
library(scales)

# ── 0. Colours & order ────────────────────────────────────────────────────────
# Manuscript GS colour for scatter points
GS_COL <- "#D55E00"

# Trajectory colours for fitted lines
TRAJ_COLS <- c(
  "EKC-shaped*"       = "#2166ac",
  "Monotone increase" = "#d73027",
  "U-shape"           = "#f4a582",
  "Monotone decrease" = "#4dac26"
)

TRAJ_ORDER <- c("EKC-shaped*", "Monotone increase", "U-shape", "Monotone decrease")

# ── 1. Data (already loaded in session) ───────────────────────────────────────
df <- master_all_data %>%
  distinct(iso3, year, .keep_all = TRUE)

seg <- segmented_results_all_countries_log_income_gdppc_ppp %>%
  filter(model_status == "OK",
         gns_Global_group == "Global South",
         EKC_support == 0) %>%
  mutate(
    trajectory = case_when(
      slope_pre_per_log10 >  0 & slope_post_per_log10 <  0  ~ "EKC-shaped*",
      slope_pre_per_log10 >  0 & slope_post_per_log10 >= 0  ~ "Monotone increase",
      slope_pre_per_log10 <= 0 & slope_post_per_log10 >  0  ~ "U-shape",
      slope_pre_per_log10 <= 0 & slope_post_per_log10 <= 0  ~ "Monotone decrease",
      TRUE ~ "Other"
    ),
    trajectory = factor(trajectory, levels = TRAJ_ORDER),
    yr_start   = as.integer(str_sub(years_used, 1, 4)),
    yr_end     = as.integer(str_sub(years_used, 6, 9)),
    bp_log     = log10(bp_income)
  ) %>%
  arrange(trajectory, country)

# ── 2. Per-country fitted line + scatter (actual values, log-scaled in plot) ──
make_panel_data <- function(iso_code, row) {
  
  sub <- df %>%
    filter(iso3 == iso_code,
           year >= row$yr_start,
           year <= row$yr_end) %>%
    dplyr::select(gdp_pc_ppp_best, landings_per_eez_1000km2) %>%
    drop_na() %>%
    filter(gdp_pc_ppp_best > 0, landings_per_eez_1000km2 > 0) %>%
    mutate(lx = log10(gdp_pc_ppp_best),
           ly = log10(landings_per_eez_1000km2))
  
  if (nrow(sub) < 5) return(list(pts = NULL, fit = NULL))
  
  b1        <- row$slope_pre_per_log10
  b2        <- row$slope_post_per_log10 - b1
  bp        <- row$bp_log
  intercept <- mean(sub$ly - (b1 * sub$lx + b2 * pmax(0, sub$lx - bp)))
  
  grid    <- seq(min(sub$lx), max(sub$lx), length.out = 300)
  ly_fit  <- intercept + b1 * grid + b2 * pmax(0, grid - bp)
  
  list(
    # back-transform to actual values for log-scale axes
    pts = tibble(iso3 = iso_code,
                 x    = 10^sub$lx,
                 y    = 10^sub$ly),
    fit = tibble(iso3  = iso_code,
                 x_fit = 10^grid,
                 y_fit = 10^ly_fit)
  )
}

pts_list <- vector("list", nrow(seg))
fit_list <- vector("list", nrow(seg))

for (i in seq_len(nrow(seg))) {
  res           <- make_panel_data(seg$iso3[i], seg[i, ])
  pts_list[[i]] <- res$pts
  fit_list[[i]] <- res$fit
}

pts_all <- bind_rows(pts_list)
fit_all <- bind_rows(fit_list)

# ── 3. Panel metadata & factor order ─────────────────────────────────────────
meta <- seg %>%
  dplyr::select(iso3, country, trajectory, bp_log, bp_income) %>%
  mutate(
    # country name only, truncated if needed — matching paper style
    panel_label = if_else(nchar(country) > 20,
                          paste0(str_sub(country, 1, 18), "\u2026"),
                          country),
    # BP label formatted as "BP = X,XXX" (actual income, comma-formatted)
    bp_label    = paste0("BP = ", formatC(round(bp_income), format = "d",
                                          big.mark = ","))
  )

panel_order <- meta %>% arrange(trajectory, country) %>% pull(panel_label)

pts_all <- left_join(pts_all, meta, by = "iso3") %>%
  mutate(panel_label = factor(panel_label, levels = panel_order))

fit_all <- left_join(fit_all, meta, by = "iso3") %>%
  mutate(panel_label = factor(panel_label, levels = panel_order))

bp_annot <- meta %>%
  mutate(panel_label = factor(panel_label, levels = panel_order))

# ── 4. Plot ───────────────────────────────────────────────────────────────────
p <- ggplot() +
  
  # --- scatter: GS colour ---
  geom_point(data = pts_all,
             aes(x = x, y = y),
             colour = GS_COL, size = 1.2, alpha = 0.50, shape = 16) +
  
  # --- fitted line: trajectory colour ---
  geom_line(data = fit_all,
            aes(x = x_fit, y = y_fit, colour = trajectory),
            linewidth = 1.0) +
  
  # --- dummy point for legend (GS scatter) ---
  geom_point(data = tibble(x = NA_real_, y = NA_real_,
                           gs_label    = "Global South"),
             aes(x = x, y = y, fill = gs_label),
             shape = 21, colour = "white", size = 2, na.rm = TRUE) +
  
  # --- scales ---
  scale_x_log10(
    breaks = c(250, 1000, 5000, 25000, 100000),
    labels = label_number(scale_cut = cut_short_scale(), accuracy = 1)
  ) +
  scale_y_log10(
    labels = label_number(accuracy = 0.001, drop0trailing = TRUE)
  ) +
  scale_colour_manual(
    values = TRAJ_COLS,
    name   = "Fitted line \u2014 trajectory type",
    guide  = guide_legend(order = 1, title.position = "top",
                          override.aes = list(linewidth = 1.8))
  ) +
  scale_fill_manual(
    values = c("Global South" = GS_COL),
    name   = "Scatter point",
    guide  = guide_legend(order = 2, title.position = "top",
                          override.aes = list(shape = 16, size = 2.5,
                                              colour = GS_COL))
  ) +
  
  # --- facets ---
  facet_wrap(~ panel_label, ncol = 10, scales = "free") +
  
  # --- labels ---
  labs(
    x = "GDP per capita, PPP (USD) \u2014 log scale",
    y = "Fishing intensity (t/km\u00b2/yr) \u2014 log scale"
  ) +
  
  # --- theme matching paper figure ---
  theme_bw(base_size = 7, base_family = "") +
  theme(
    # panel
    panel.grid.major  = element_blank(),
    panel.grid.minor  = element_blank(),
    panel.border      = element_rect(colour = "#aaaaaa", linewidth = 0.4,
                                     fill = NA),
    panel.spacing.x   = unit(0.3, "lines"),
    panel.spacing.y   = unit(0.3, "lines"),
    panel.background  = element_rect(fill = "white"),
    
    # strip: wrapped country name, no background box
    strip.background  = element_blank(),
    strip.text        = element_text(size = 7, face = "plain",
                                     margin = margin(b = 2, t = 1)),
    
    # axes
    axis.text.x       = element_text(size = 4.5, angle = 0),
    axis.text.y       = element_text(size = 4.5),
    axis.title        = element_text(size = 8.5, face = "plain"),
    axis.ticks        = element_line(linewidth = 0.2, colour = "#888888"),
    axis.ticks.length = unit(0.06, "cm"),
    
    # legend
    legend.position      = "bottom",
    legend.direction     = "horizontal",
    legend.box           = "horizontal",
    legend.title         = element_text(size = 8, face = "plain"),
    legend.text          = element_text(size = 7.5),
    legend.key.width     = unit(1.4, "cm"),
    legend.key.height    = unit(0.4, "cm"),
    legend.margin        = margin(t = 3, b = 0),
    legend.box.spacing   = unit(0.1, "cm"),
    legend.background    = element_blank(),
    
    # plot margins
    plot.margin          = margin(4, 4, 2, 4),
    plot.background      = element_rect(fill = "white", colour = NA)
  )

p

# ══════════════════════════════════════════════════════════════════════════════
#  FIGURE — Non-EKC countries, Global North (same style)
# ══════════════════════════════════════════════════════════════════════════════
seg_gn <- segmented_results_all_countries_log_income_gdppc_ppp %>%
  filter(model_status == "OK",
         gns_Global_group == "Global North",
         EKC_support == 0) %>%
  mutate(
    trajectory = case_when(
      slope_pre_per_log10 >  0 & slope_post_per_log10 <  0  ~ "EKC-shaped*",
      slope_pre_per_log10 >  0 & slope_post_per_log10 >= 0  ~ "Monotone increase",
      slope_pre_per_log10 <= 0 & slope_post_per_log10 >  0  ~ "U-shape",
      slope_pre_per_log10 <= 0 & slope_post_per_log10 <= 0  ~ "Monotone decrease",
      TRUE ~ "Other"
    ),
    trajectory = factor(trajectory, levels = TRAJ_ORDER),
    yr_start   = as.integer(str_sub(years_used, 1, 4)),
    yr_end     = as.integer(str_sub(years_used, 6, 9)),
    bp_log     = log10(bp_income)
  ) %>%
  arrange(trajectory, country)

pts_list_gn <- vector("list", nrow(seg_gn))
fit_list_gn <- vector("list", nrow(seg_gn))

for (i in seq_len(nrow(seg_gn))) {
  res              <- make_panel_data(seg_gn$iso3[i], seg_gn[i, ])
  pts_list_gn[[i]] <- res$pts
  fit_list_gn[[i]] <- res$fit
}

pts_gn <- bind_rows(pts_list_gn)
fit_gn <- bind_rows(fit_list_gn)

meta_gn <- seg_gn %>%
  dplyr::select(iso3, country, trajectory, bp_log, bp_income) %>%
  mutate(
    panel_label = if_else(nchar(country) > 20,
                          paste0(str_sub(country, 1, 18), "\u2026"),
                          country)
  )

panel_order_gn <- meta_gn %>% arrange(trajectory, country) %>% pull(panel_label)

pts_gn <- left_join(pts_gn, meta_gn, by = "iso3") %>%
  mutate(panel_label = factor(panel_label, levels = panel_order_gn))
fit_gn <- left_join(fit_gn, meta_gn, by = "iso3") %>%
  mutate(panel_label = factor(panel_label, levels = panel_order_gn))

p_gn <- ggplot() +
  geom_point(data = pts_gn,
             aes(x = x, y = y),
             colour = "#0072B2", size = 1.2, alpha = 0.50, shape = 16) +
  geom_line(data = fit_gn,
            aes(x = x_fit, y = y_fit, colour = trajectory),
            linewidth = 1.0) +
  geom_point(data = tibble(x = NA_real_, y = NA_real_,
                           gs_label = "Global North"),
             aes(x = x, y = y, fill = gs_label),
             shape = 21, colour = "white", size = 2, na.rm = TRUE) +
  scale_x_log10(
    breaks = c(250, 1000, 5000, 25000, 100000),
    labels = label_number(scale_cut = cut_short_scale(), accuracy = 1)
  ) +
  scale_y_log10(
    labels = label_number(accuracy = 0.001, drop0trailing = TRUE)
  ) +
  scale_colour_manual(
    values = TRAJ_COLS,
    name   = "Fitted line \u2014 trajectory type",
    guide  = guide_legend(order = 1, title.position = "top",
                          override.aes = list(linewidth = 1.8))
  ) +
  scale_fill_manual(
    values = c("Global North" = "#0072B2"),
    name   = "Scatter point",
    guide  = guide_legend(order = 2, title.position = "top",
                          override.aes = list(shape = 16, size = 2.5,
                                              colour = "#0072B2"))
  ) +
  facet_wrap(~ panel_label, ncol = 3, scales = "free") +
  labs(
    x = "GDP per capita, PPP (USD) \u2014 log scale",
    y = "Fishing intensity (t/km\u00b2/yr) \u2014 log scale"
  ) +
  theme_bw(base_size = 7, base_family = "") +
  theme(
    panel.grid.major  = element_blank(),
    panel.grid.minor  = element_blank(),
    panel.border      = element_rect(colour = "#aaaaaa", linewidth = 0.4,
                                     fill = NA),
    panel.spacing.x   = unit(0.3, "lines"),
    panel.spacing.y   = unit(0.3, "lines"),
    panel.background  = element_rect(fill = "white"),
    strip.background  = element_blank(),
    strip.text        = element_text(size = 11, face = "plain",
                                     margin = margin(b = 3, t = 2)),
    axis.text.x       = element_text(size = 8),
    axis.text.y       = element_text(size = 8),
    axis.title        = element_text(size = 12, face = "plain"),
    axis.ticks        = element_line(linewidth = 0.2, colour = "#888888"),
    axis.ticks.length = unit(0.06, "cm"),
    legend.position      = "bottom",
    legend.direction     = "horizontal",
    legend.box           = "horizontal",
    legend.title         = element_text(size = 12, face = "plain"),
    legend.text          = element_text(size = 11),
    legend.key.width     = unit(2.0, "cm"),
    legend.key.height    = unit(0.6, "cm"),
    legend.margin        = margin(t = 3, b = 0),
    legend.box.spacing   = unit(0.1, "cm"),
    legend.background    = element_blank(),
    plot.margin          = margin(4, 4, 2, 4),
    plot.background      = element_rect(fill = "white", colour = NA)
  )

p_gn

# ══════════════════════════════════════════════════════════════════════════════
#  TABLE — Trajectory classification of non-EKC countries (GN + GS)
# ══════════════════════════════════════════════════════════════════════════════
seg_all <- segmented_results_all_countries_log_income_gdppc_ppp %>%
  filter(model_status == "OK", EKC_support == 0) %>%
  mutate(
    trajectory = case_when(
      slope_pre_per_log10 >  0 & slope_post_per_log10 <  0  ~ "EKC-shaped*",
      slope_pre_per_log10 >  0 & slope_post_per_log10 >= 0  ~ "Monotone increase",
      slope_pre_per_log10 <= 0 & slope_post_per_log10 >  0  ~ "U-shape",
      slope_pre_per_log10 <= 0 & slope_post_per_log10 <= 0  ~ "Monotone decrease",
      TRUE ~ "Other"
    ),
    trajectory = factor(trajectory, levels = TRAJ_ORDER)
  ) %>%
  arrange(trajectory, gns_Global_group, country)

tbl_final <- seg_all %>%
  group_by(trajectory, gns_Global_group) %>%
  summarise(n = n(), .groups = "drop") %>%
  pivot_wider(names_from  = gns_Global_group,
              values_from = n,
              values_fill = 0) %>%
  rename(Trajectory     = trajectory,
         GN             = `Global North`,
         GS             = `Global South`)

tbl_final

# ggsave(
#   filename = "supporting/no_ekc_plots/fig_nonEKC_GS.png",
#   plot     = p,
#   width    = 9.32,
#   height   = 8.42,
#   units    = "in",
#   dpi      = 600
# )
.save(p, 'Fig_S_nonEKC_GS', 9.32, 8.42, 600)
.save(p_gn, 'Fig_S_nonEKC_GN', 9.32, 8.42, 600)


## ===== ORIGINAL supporting/Figure_6_unscaled.R =====
# ============================================================
# FIG_3 — EKC-only 12-panel, FREE SCALE per panel
# Each panel has its own x/y limits (no global scaling)
# ============================================================

graphics.off()

suppressPackageStartupMessages({
  library(dplyr)
  library(tibble)
  library(ggplot2)
  library(scales)
  library(purrr)
  library(segmented)
  library(MASS)
  library(grid)
})

if (!requireNamespace("patchwork", quietly = TRUE)) install.packages("patchwork")
if (!requireNamespace("cowplot",   quietly = TRUE)) install.packages("cowplot")
suppressPackageStartupMessages({
  library(patchwork)
  library(cowplot)
})

stopifnot(exists("master_all_data"))
stopifnot(exists("analyze_country_loglog"))

# -------------------------
# USER CONTROLS
# -------------------------
SEED        <- 20260124
N_PER_GROUP <- 6
NCOL_GRID   <- 3

MIN_N            <- 12
MIN_INCOME_RATIO <- 1.8

# -------------------------
# Helpers
# -------------------------
dot_grob <- function(col, cex = 0.75) {
  grid::pointsGrob(
    x = unit(0.5, "npc"), y = unit(0.5, "npc"),
    pch = 16, gp = grid::gpar(col = col), size = unit(cex, "char")
  )
}

three_ticks <- function(lim) {
  stopifnot(length(lim) == 2, all(is.finite(lim)), all(lim > 0))
  10^seq(log10(lim[1]), log10(lim[2]), length.out = 3)
}

# ------------------------------------------------------------
# 1) Run regression pipeline for ALL ISO3
# ------------------------------------------------------------
iso_list <- master_all_data %>%
  distinct(iso3) %>%
  filter(!is.na(iso3), iso3 != "") %>%
  arrange(iso3) %>%
  pull(iso3) %>%
  as.character()

res_all <- lapply(iso_list, function(cc) {
  analyze_country_loglog(cc, min_n = MIN_N, min_income_ratio = MIN_INCOME_RATIO)
})

stats_tbl_all <- dplyr::bind_rows(lapply(res_all, `[[`, "stats")) %>%
  mutate(iso3 = toupper(trimws(iso3)))

# ------------------------------------------------------------
# 2) EKC-only pool
# ------------------------------------------------------------
ekc_pool <- stats_tbl_all %>%
  filter(model_status == "OK", EKC_support == 1,
         !is.na(gns_Global_group),
         gns_Global_group %in% c("Global North", "Global South"))

gn_pool <- ekc_pool %>% filter(gns_Global_group == "Global North") %>%
  pull(iso3) %>% unique() %>% sort()
gs_pool <- ekc_pool %>% filter(gns_Global_group == "Global South") %>%
  pull(iso3) %>% unique() %>% sort()

if (length(gn_pool) < N_PER_GROUP) stop("Not enough GN EKC countries for N_PER_GROUP.")
if (length(gs_pool) < N_PER_GROUP) stop("Not enough GS EKC countries for N_PER_GROUP.")

# Country selection — two options:
# OPTION A (active): hard-coded to reproduce Fig_6Scaled exactly
# OPTION B: random sample — set USE_RANDOM <- TRUE and adjust SEED above
USE_RANDOM <- FALSE

if (USE_RANDOM) {
  set.seed(SEED)
  gn_pick <- sample(gn_pool, N_PER_GROUP, replace = FALSE)
  gs_pick <- sample(gs_pool, N_PER_GROUP, replace = FALSE)
} else {
  ## Note: the example countries are no longer fixed by hand. They are read from the selection with
  ## an explicit rule that 24_review_sensitivities.R writes (results/<series>/examples_12_countries.csv)
  .ex <- read.csv(file.path(DIR_RES, SRC, "examples_12_countries.csv"))
  gn_pick <- .ex$iso3[.ex$grp_UNCTAD == "Global North"]; gs_pick <- .ex$iso3[.ex$grp_UNCTAD == "Global South"]
}
ord <- c(gn_pick, gs_pick)

cat("\nSelected GN:", paste(gn_pick, collapse = ", "), "\n")
cat("Selected GS:", paste(gs_pick, collapse = ", "), "\n")

res_map      <- setNames(res_all, toupper(trimws(iso_list)))
res_sel      <- res_map[ord]
stats_sel    <- dplyr::bind_rows(lapply(res_sel, `[[`, "stats")) %>%
  mutate(iso3 = toupper(trimws(iso3)))
per_year_sel <- lapply(res_sel, `[[`, "per_year")

stopifnot(all(stats_sel$model_status == "OK"))
stopifnot(all(stats_sel$EKC_support  == 1))

# ------------------------------------------------------------
# 3) Refit segmented for each selected panel (fit + CI)
# ------------------------------------------------------------
fit_one_panel <- function(df, n_grid = 160, n_sim = 1500) {
  stopifnot(all(c("income","landing_intensity_eez",
                  "log10_income","log10_intensity") %in% names(df)))
  
  df <- df %>%
    filter(is.finite(log10_income), is.finite(log10_intensity)) %>%
    arrange(log10_income)
  
  m0   <- lm(log10_intensity ~ log10_income, data = df)
  psi0 <- median(df$log10_income, na.rm = TRUE)
  mseg <- segmented::segmented(m0, seg.Z = ~log10_income, psi = psi0)
  
  bp_log <- as.numeric(mseg$psi[, "Est."])[1]
  bp_inc <- 10^bp_log
  
  inc_grid <- 10^seq(log10(min(df$income, na.rm = TRUE)),
                     log10(max(df$income, na.rm = TRUE)),
                     length.out = n_grid)
  xg    <- log10(inc_grid)
  hinge <- pmax(0, xg - bp_log)
  
  b       <- coef(mseg)
  V       <- vcov(mseg)
  b0_name <- "(Intercept)"
  b1_name <- "log10_income"
  b2_name <- names(b)[grepl("^U1\\.", names(b))]
  
  sims <- MASS::mvrnorm(n = n_sim, mu = b, Sigma = V)
  if (is.vector(sims)) sims <- matrix(sims, nrow = 1)
  
  ysim_log <- outer(sims[, b0_name], rep(1, length(xg))) +
    outer(sims[, b1_name], xg) +
    outer(sims[, b2_name], hinge)
  
  fit_log <- as.numeric(predict(mseg, newdata = data.frame(log10_income = xg)))
  lwr_log <- apply(ysim_log, 2, quantile, probs = 0.025, na.rm = TRUE, names = FALSE)
  upr_log <- apply(ysim_log, 2, quantile, probs = 0.975, na.rm = TRUE, names = FALSE)
  
  tibble(
    income    = inc_grid,
    yhat      = 10^fit_log,
    lwr       = 10^lwr_log,
    upr       = 10^upr_log,
    bp_income = bp_inc
  )
}

pred_sel <- purrr::map(per_year_sel, fit_one_panel)

# ------------------------------------------------------------
# 4) Panel plot function — FREE SCALE per panel
# ------------------------------------------------------------
make_panel <- function(i, show_x_labels = TRUE) {
  st <- stats_sel[i, ]
  df <- per_year_sel[[i]]
  pr <- pred_sel[[i]]
  
  dot_col  <- if (st$gns_Global_group == "Global North") "#0072B2" else "#D55E00"
  bp_txt   <- formatC(st$bp_income, format = "f", digits = 0, big.mark = ",")
  # DEVIATION requested (2026-12-04): "Post" = Delta post (change per doubling of income = slope x log10(2)), as in Figure 4. The original printed the slope
  post_txt <- sprintf("%.2f", st$slope_post_per_log10 * log10(2))
  
  # per-panel limits
  x_vals <- c(df$income, pr$income)
  y_vals <- c(df$landing_intensity_eez, pr$lwr, pr$upr)
  x_vals <- x_vals[is.finite(x_vals) & x_vals > 0]
  y_vals <- y_vals[is.finite(y_vals) & y_vals > 0]
  
  xlim <- range(x_vals)
  ylim <- range(y_vals)
  ylim[2] <- ylim[2] * 2.2   # headroom for BP label
  
  xbreak <- three_ticks(xlim)
  ybreak <- three_ticks(ylim)
  
  x_center <- 10^mean(log10(xlim))
  x_br     <- xlim[2] / 1.10
  # fixed 10% up from bottom in log space — same relative position across all panels
  y_br     <- 10^(log10(ylim[1]) + 0.10 * (log10(ylim[2]) - log10(ylim[1])))
  
  show_y_labels <- ((i - 1) %% NCOL_GRID == 0)
  
  p <- ggplot() +
    geom_point(data = df, aes(income, landing_intensity_eez),
               size = 1.6, alpha = 0.75, color = dot_col) +
    geom_ribbon(data = pr, aes(income, ymin = lwr, ymax = upr),
                fill = "grey70", alpha = 0.45) +
    geom_line(data = pr, aes(income, yhat),
              linewidth = 0.70, color = "black") +
    geom_vline(xintercept = st$bp_income,
               linetype = "dotted", linewidth = 0.35, color = "black") +
    geom_text(
      data = tibble(x = x_center, y = ylim[2],
                    lab = paste0("BP = ", bp_txt)),
      aes(x = x, y = y, label = lab),
      inherit.aes = FALSE, hjust = 0.5, vjust = 1.15, size = 3.0
    ) +
    geom_label(
      data = tibble(x = x_br, y = y_br,
                    lab = paste0("Post = ", post_txt)),
      aes(x = x, y = y, label = lab),
      inherit.aes = FALSE, hjust = 1, vjust = 0,
      size = 2.6, label.size = 0, fill = "white", alpha = 0.75
    ) +
    scale_x_log10(limits = xlim, breaks = xbreak,
                  labels = scales::comma, minor_breaks = NULL) +
    scale_y_log10(limits = ylim, breaks = ybreak,
                  labels = label_number(accuracy = 0.001, trim = TRUE),
                  minor_breaks = NULL) +
    coord_cartesian(xlim = xlim, ylim = ylim, clip = "off") +
    labs(title = paste0(st$country, " \u2014 ", st$iso3), x = NULL, y = NULL) +
    theme_bw(base_size = 8) +
    theme(
      panel.grid = element_blank(),
      plot.title = element_text(size = 9, hjust = 0.5),
      axis.text  = element_text(size = 7)
    )
  
  if (!isTRUE(show_x_labels)) p <- p + theme(axis.text.x = element_blank())
  if (!isTRUE(show_y_labels)) p <- p + theme(axis.text.y = element_blank())
  
  p
}

# ------------------------------------------------------------
# 5) Build grid
# ------------------------------------------------------------
n_panels   <- length(ord)
nrow_grid  <- ceiling(n_panels / NCOL_GRID)
show_vec   <- rep(FALSE, n_panels)
bottom_idx <- ((nrow_grid - 1) * NCOL_GRID + 1):n_panels
show_vec[bottom_idx] <- TRUE

plots <- purrr::map2(seq_len(n_panels), show_vec, make_panel)

grid_plot <- patchwork::wrap_plots(plots, ncol = NCOL_GRID) +
  patchwork::plot_annotation(
    theme = theme(plot.margin = margin(t = 22, r = 10, b = 26, l = 14))
  )

# ------------------------------------------------------------
# 6) Figure-level labels + global axis titles
# ------------------------------------------------------------
leg_down <- 0.015

final_plot <- cowplot::ggdraw(grid_plot) +
  cowplot::draw_grob(dot_grob("#0072B2", cex = 0.75),
                     x = 0.34, y = 0.986 - leg_down, width = 0.010, height = 0.010) +
  cowplot::draw_label("Global North",
                      x = 0.355, y = 0.993 - leg_down,
                      hjust = 0, vjust = 0.5, size = 10) +
  cowplot::draw_grob(dot_grob("#D55E00", cex = 0.75),
                     x = 0.58, y = 0.986 - leg_down, width = 0.010, height = 0.010) +
  cowplot::draw_label("Global South",
                      x = 0.595, y = 0.993 - leg_down,
                      hjust = 0, vjust = 0.5, size = 10) +
  cowplot::draw_label("GDP per capita, PPP (USD) \u2014 log scale",
                      x = 0.5, y = 0.018, hjust = 0.5, size = 12) +
  cowplot::draw_label(
    expression(paste("Fishing intensity (t km"^-2, " yr"^-1, ") \u2014 log scale")),
    x = 0.02, y = 0.5, angle = 90, vjust = 0.5, size = 12
  )

print(final_plot)

cat("\nEKC-only pool size:", n_distinct(ekc_pool$iso3), "\n")

# ------------------------------------------------------------
# 7) Save
# ------------------------------------------------------------
ggsave(
  filename = file.path(OUTDIR, "Fig_6_unscaled.png"),
  plot     = final_plot,
  width    = 5.7,
  height   = 7.4,
  units    = "in",
  dpi      = 600
)
ggsave(file.path(OUTDIR, "Fig_6_unscaled.pdf"), plot = final_plot, width = 5.7, height = 7.4, units = "in", device = grDevices::cairo_pdf, bg = "white")
