## This file contains, unchanged, the original plotting code of R/Fig_6Scaled.R;
## only the DATA objects are replaced (via 08_prelude.R) and saving is switched on. Deviations: see the "DEVIATION" comments.
.a <- commandArgs(FALSE); .sd <- dirname(sub("--file=","",.a[grep("--file=",.a)])); if(length(.sd)==0||.sd=="") .sd <- "."
source(file.path(.sd, "08_prelude.R"))
.save <- function(p, name, w, h, dpi = 600){ ggplot2::ggsave(file.path(OUTDIR, paste0(name, ".png")), p, width = w, height = h, units = "in", dpi = dpi, bg = "white")
  ggplot2::ggsave(file.path(OUTDIR, paste0(name, ".pdf")), p, width = w, height = h, units = "in", device = grDevices::cairo_pdf, bg = "white"); invisible(NULL) }
# ============================================================
# FIG_3 — EKC-only 12-panel (or 2*N_PER_GROUP) figure — GLOBAL SCALE
# Uses YOUR analyze_country_loglog() results for selection (guaranteed consistent)
# Re-fits segmented ONLY for the selected panels to draw fit + CI ribbon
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

## Note: axis ticks at round values (1, 3 and 10 per decade on x; powers of 10 on y)
nice3_global_breaks <- function(xlim) {
  stopifnot(length(xlim) == 2, all(is.finite(xlim)), all(xlim > 0))
  b <- as.vector(outer(c(1, 3), 10^(0:7))); b[b >= xlim[1] & b <= xlim[2]]
}

three_ticks_y <- function(ylim) {
  stopifnot(length(ylim) == 2, all(is.finite(ylim)), all(ylim > 0))
  b <- 10^(-6:4); b[b >= ylim[1] & b <= ylim[2]]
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
# OPTION B (commented): random sample — set USE_RANDOM <- TRUE and adjust SEED above
USE_RANDOM <- FALSE

if (USE_RANDOM) {
  set.seed(SEED)
  gn_pick <- sample(gn_pool, N_PER_GROUP, replace = FALSE)
  gs_pick <- sample(gs_pool, N_PER_GROUP, replace = FALSE)
} else {
  ## Note: the example countries are no longer fixed by hand; they are read from the selection by an
  ## explicit rule that 24_review_sensitivities.R writes (results/<series>/examples_12_countries.csv)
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
# 4) GLOBAL x/y limits (tightened) based on what is actually plotted
# ------------------------------------------------------------
x_all <- c(
  unlist(lapply(per_year_sel, \(d) d$income), use.names = FALSE),
  unlist(lapply(pred_sel,     \(p) p$income), use.names = FALSE)
)
y_all <- c(
  unlist(lapply(per_year_sel, \(d) d$landing_intensity_eez), use.names = FALSE),
  unlist(lapply(pred_sel,     \(p) p$lwr), use.names = FALSE),
  unlist(lapply(pred_sel,     \(p) p$upr), use.names = FALSE)
)

x_all <- x_all[is.finite(x_all) & x_all > 0]
y_all <- y_all[is.finite(y_all) & y_all > 0]

qx <- quantile(x_all, c(0.02, 0.98), na.rm = TRUE)
qy <- quantile(y_all, c(0.02, 0.98), na.rm = TRUE)

pad_x <- 0.06
pad_y <- 0.08

global_xlim    <- 10^(log10(as.numeric(qx)) + c(-pad_x, +pad_x))
global_ylim    <- 10^(log10(as.numeric(qy)) + c(-pad_y, +pad_y))
global_ylim[2] <- global_ylim[2] * 4      # DEVIATION: more space at the top so that the breakpoint label does not cover the data (was 1.30)

global_xbreak <- nice3_global_breaks(global_xlim)
global_ybreak <- three_ticks_y(global_ylim)

# ------------------------------------------------------------
# 5) Panel plot function — GLOBAL SCALE
# ------------------------------------------------------------
make_panel <- function(i, show_x_labels = TRUE) {
  st <- stats_sel[i, ]
  df <- per_year_sel[[i]]
  pr <- pred_sel[[i]]
  
  dot_col  <- if (st$gns_Global_group == "Global North") "#0072B2" else "#D55E00"
  bp_txt   <- formatC(st$bp_income, format = "f", digits = 0, big.mark = ",")
  # DEVIATION requested: "Post" = delta_post_per_2x (the original printed the slope)
  post_txt <- sprintf("%.2f", st$delta_post_per_2x)
  
  x_center      <- 10^mean(log10(global_xlim))
  x_br          <- global_xlim[2] / 1.10
  y_br          <- global_ylim[1] * 1.20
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
      data = tibble(x = x_center, y = global_ylim[2],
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
    scale_x_log10(limits = global_xlim, breaks = global_xbreak,
                  labels = function(v) scales::comma(v), minor_breaks = NULL) +
    scale_y_log10(limits = global_ylim, breaks = global_ybreak,
                  labels = function(v) format(v, scientific = FALSE, drop0trailing = TRUE, trim = TRUE),
                  minor_breaks = NULL) +
    coord_cartesian(xlim = global_xlim, ylim = global_ylim, clip = "off") +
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
# 6) Build grid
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
# 7) Figure-level labels + global axis titles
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
.save(final_plot, 'Fig_6', 5.7, 7.4, 600)

cat("\nEKC-only pool size:", n_distinct(ekc_pool$iso3), "\n")
cat("GLOBAL xlim:", paste(signif(global_xlim, 4), collapse = " to "), "\n")
cat("GLOBAL ylim:", paste(signif(global_ylim, 4), collapse = " to "), "\n")

# ------------------------------------------------------------
# 8) Save
# ------------------------------------------------------------
# ggsave(
#   filename = "results/Fig_3_EKC_scaled.png",
#   plot     = final_plot,
#   width    = 5.7,
#   height   = 7.4,
#   units    = "in",
#   dpi      = 600
# )