## This file contains, unchanged, the original plotting code of R/Fig_7v2.R;
## only the DATA objects are replaced (via 08_prelude.R) and saving is switched on. Deviations: see the "DEVIATION" comments.
## DEVIATION requested (2026-12-04): no bold text (labels, axis titles and legend titles in plain type).
.a <- commandArgs(FALSE); .sd <- dirname(sub("--file=","",.a[grep("--file=",.a)])); if(length(.sd)==0||.sd=="") .sd <- "."
source(file.path(.sd, "08_prelude.R"))
.save <- function(p, name, w, h, dpi = 600){ ggplot2::ggsave(file.path(OUTDIR, paste0(name, ".png")), p, width = w, height = h, units = "in", dpi = dpi, bg = "white")
  ggplot2::ggsave(file.path(OUTDIR, paste0(name, ".pdf")), p, width = w, height = h, units = "in", device = grDevices::cairo_pdf, bg = "white"); invisible(NULL) }
# ============================================================
# STAGE-2 BREAKPOINT ~ GOVERNANCE (WLS)
# - No artificial bootstrap ribbon
# - Shows each country's breakpoint CI as vertical error bars
# - Fits weighted regression on log10(bp_income) using inverse-variance weights
# - Optional: small 95% CONFIDENCE band for the MEAN relationship (not prediction)
# ============================================================

suppressPackageStartupMessages({
  library(dplyr)
  library(ggplot2)
  library(scales)
  library(ggrepel)
})

stopifnot(exists("segmented_results_all_countries_log_income_gdppc_ppp"))

need_cols <- c(
  "iso3","gns_Global_group","model_status","EKC_support","davies_p",
  "bp_income","ci_lo","ci_hi","wgi_PC1_near_bp"
)
miss <- setdiff(need_cols, names(segmented_results_all_countries_log_income_gdppc_ppp))
if (length(miss) > 0) stop("Missing columns: ", paste(miss, collapse = ", "))

# ------------------------------------------------------------
# 1) FILTER: EKC-support + governance + breakpoint CI
# ------------------------------------------------------------
all_breakers <- segmented_results_all_countries_log_income_gdppc_ppp %>%
  filter(
    model_status == "OK",
    EKC_support == 1,
    !is.na(davies_p) & davies_p < 0.05,
    !is.na(bp_income) & bp_income > 0,
    !is.na(ci_lo) & !is.na(ci_hi),
    ci_lo > 0, ci_hi > 0,
    !is.na(wgi_PC1_near_bp)
  )

# ------------------------------------------------------------
# 2) IQR outlier removal on bp_income (your original logic)
# ------------------------------------------------------------
Q1 <- quantile(all_breakers$bp_income, 0.25, na.rm = TRUE)
Q3 <- quantile(all_breakers$bp_income, 0.75, na.rm = TRUE)
IQR_val <- Q3 - Q1

breakers_clean <- all_breakers %>%
  filter(
    bp_income >= (Q1 - 1.5 * IQR_val),
    bp_income <= (Q3 + 1.5 * IQR_val)
  ) %>%
  mutate(
    log10_bp = log10(bp_income),
    # SE on log10 scale derived from breakpoint CI:
    # log10(ci_hi) - log10(ci_lo) = 2*1.96*SE  => SE = range/(2*1.96)
    se_log10_bp = (log10(ci_hi) - log10(ci_lo)) / (2 * 1.96),
    w_invvar = 1 / (se_log10_bp^2)
  ) %>%
  filter(is.finite(se_log10_bp), se_log10_bp > 0, is.finite(w_invvar), w_invvar > 0)

# ------------------------------------------------------------
# 3) WEIGHTED STAGE-2 MODEL (WLS)
# ------------------------------------------------------------
fit_wls <- lm(log10_bp ~ wgi_PC1_near_bp, data = breakers_clean, weights = w_invvar)

# ------------------------------------------------------------
# 4) GRID + (OPTIONAL) 95% CONFIDENCE BAND FOR THE MEAN
# ------------------------------------------------------------
wgi_seq <- seq(
  min(breakers_clean$wgi_PC1_near_bp, na.rm = TRUE),
  max(breakers_clean$wgi_PC1_near_bp, na.rm = TRUE),
  length.out = 200
)
wgi_range <- data.frame(wgi_PC1_near_bp = wgi_seq)

pred_ci <- predict(fit_wls, newdata = wgi_range, interval = "confidence")

wgi_range$fit <- 10^pred_ci[, "fit"]
wgi_range$lwr <- 10^pred_ci[, "lwr"]
wgi_range$upr <- 10^pred_ci[, "upr"]

# ------------------------------------------------------------
# 5) COLORS (Okabe-Ito)
# ------------------------------------------------------------
okabe_ito_colors <- c("Global North" = "#0072B2", "Global South" = "#D55E00")

# ------------------------------------------------------------
# 6) FINAL PLOT (NO BOX, TICKS OUTSIDE; KEEP LEGEND TOP)
# ------------------------------------------------------------
p <- ggplot() +
  
  # A) small mean-confidence ribbon (optional)
  geom_ribbon(
    data = wgi_range,
    aes(x = wgi_PC1_near_bp, ymin = lwr, ymax = upr),
    fill = "black", alpha = 0.12
  ) +
  
  # B) WLS fitted line
  geom_line(
    data = wgi_range,
    aes(x = wgi_PC1_near_bp, y = fit),
    color = "black", linewidth = 1.0
  ) +
  
  # C) Per-country breakpoint CIs
  geom_errorbar(
    data = breakers_clean,
    aes(x = wgi_PC1_near_bp, ymin = ci_lo, ymax = ci_hi, color = gns_Global_group),
    width = 0,
    alpha = 0.35,
    linewidth = 0.6,
    show.legend = FALSE
  ) +
  
  # D) Points
  geom_point(
    data = breakers_clean,
    aes(x = wgi_PC1_near_bp, y = bp_income, color = gns_Global_group),
    size = 3.0, alpha = 0.85
  ) +
  
  # E) ISO3 labels
  geom_text_repel(
    data = breakers_clean,
    aes(x = wgi_PC1_near_bp, y = bp_income, label = iso3, color = gns_Global_group),
    size = 3.4,
    fontface = "plain",
    box.padding = 0.5,
    point.padding = 0.35,
    segment.size = 0.35,
    segment.color = "black",
    max.overlaps = Inf,
    force = 4, force_pull = 0.6, min.segment.length = 0, max.iter = 300000, max.time = 15, seed = 3,   # overlapping labels (CAN, NZL, SWE)
    show.legend = FALSE
  ) +
  
  # F) Axes
  scale_y_log10(
    labels = scales::dollar_format(accuracy = 1),
    breaks = c(1000, 2500, 5000, 10000, 25000),
    expand = expansion(mult = c(0.05, 0.12))                  # space for the labels at the upper end
  ) +
  scale_x_continuous(expand = expansion(mult = c(0.04, 0.12))) +
  scale_color_manual(values = okabe_ito_colors) +
  
  labs(
    x = "Institutional capacity (WGI PC1)",
    y = "Estimated breakpoint income (GDP per capita, PPP)",
    color = "Global group"
  ) +
  
  # NO BOX THEME + TICKS OUTSIDE + LEGEND TOP
  theme_classic(base_size = 14) +
  theme(
    # keep legend top (as before)
    legend.position = "top",
    
    # remove any remaining backgrounds (belt + suspenders)
    panel.background = element_blank(),
    plot.background  = element_blank(),
    
    # no grid
    panel.grid = element_blank(),
    
    # ticks OUTSIDE (positive length)
    axis.ticks.length = unit(0.18, "cm"),
    axis.ticks = element_line(color = "black"),
    
    # avoid clipping outward ticks
    plot.margin = margin(0.8, 1.2, 0.8, 0.8, "cm"),
    
    # your text styling
    axis.text.y = element_text(angle = 90, hjust = 0.5, vjust = 0.5, size = 10, color = "black"),
    axis.text.x = element_text(size = 10, margin = margin(t = 10), color = "black"),
    axis.title  = element_text(size = 12),
    axis.line = element_line(linewidth = 0.35, color = "black"),
    axis.ticks.x = element_line(linewidth = 0.35, color = "black"),
    axis.ticks.y = element_line(linewidth = 0.35, color = "black")
  )

print(p)

# ------------------------------------------------------------
# OPTIONAL: print model summary to console
# ------------------------------------------------------------
print(summary(fit_wls))

# ------------------------------------------------------------
# Save the plot
# ------------------------------------------------------------
# save image PNG
ggsave(
  filename = file.path(OUTDIR, "Fig_7.png"),
  plot = p,
  width = 7.46,
  height = 5.66,
  units = "in",
  dpi = 600,
  bg = "white"
)

ggsave(file.path(OUTDIR, "Fig_7.pdf"), plot = p, width = 7.46, height = 5.66, units = "in", device = grDevices::cairo_pdf, bg = "white")


## The block of supporting/Fig_Sx_Break_vs_year.R (breakpoint income against breakpoint year, former Figure S5) was removed on 2026-12-04:
## the figure left the supplement because it does not support the comparison of the relative timing of the breakpoint and its fitted lines were not reported.
