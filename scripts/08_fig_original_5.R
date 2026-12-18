## This file contains, unchanged, the original plotting code of R/Fig_5.R;
## only the DATA objects are replaced (via 08_prelude.R) and saving is switched on. Deviations: see the "DEVIATION" comments.
.a <- commandArgs(FALSE); .sd <- dirname(sub("--file=","",.a[grep("--file=",.a)])); if(length(.sd)==0||.sd=="") .sd <- "."
source(file.path(.sd, "08_prelude.R"))
.save <- function(p, name, w, h, dpi = 600){ ggplot2::ggsave(file.path(OUTDIR, paste0(name, ".png")), p, width = w, height = h, units = "in", dpi = dpi, bg = "white")
  ggplot2::ggsave(file.path(OUTDIR, paste0(name, ".pdf")), p, width = w, height = h, units = "in", device = grDevices::cairo_pdf, bg = "white"); invisible(NULL) }
# ============================================================
# Fig 5 + Wilcoxon (PRIMARY = delta_post_per_2x; NO pct usage)
# - Panel (d) now uses delta_post_per_2x (NEGATIVE values for decliners)
# - Decliners only: delta_post_per_2x < 0
# - Outlier removal (3×IQR) on |delta_post_per_2x| (screening only)
# - Wilcoxon compares delta_post_per_2x directly (negative)
# ============================================================

suppressPackageStartupMessages({
  library(dplyr)
  library(ggplot2)
  library(patchwork)
  library(scales)
  library(grid)
})

# (object segmented_results_all_countries_log_income_gdppc_ppp comes from 08_prelude.R)

add_panel_letter <- function(p, letter, size = 5) {
  p +
    labs(title = NULL) +
    annotate("text", x = -Inf, y = Inf, label = letter,
             hjust = -0.15, vjust = 1.15, size = size, fontface = "plain") +
    theme(plot.margin = margin(7, 7, 7, 7))
}

theme_axes_only <- function() {
  theme(
    panel.border = element_blank(),
    axis.line = element_line(color = "black"),
    axis.line.x.top = element_blank(),
    axis.line.y.right = element_blank(),
    panel.background = element_blank(),
    plot.background  = element_blank()
  )
}

# --- 1) DATA (EKC-supported only; GN/GS only) ---
plot_data <- segmented_results_all_countries_log_income_gdppc_ppp %>%
  dplyr::filter(model_status == "OK", EKC_support == 1) %>%
  dplyr::filter(!is.na(gns_Global_group),
                gns_Global_group %in% c("Global North", "Global South")) %>%
  dplyr::mutate(
    gns_Global_group = factor(gns_Global_group,
                              levels = c("Global North", "Global South"))
  )

test_data <- plot_data

gn_gs_colors <- c("Global North" = "#0072B2", "Global South" = "#D55E00")
shared_alpha <- 0.5

# ============================================================
# 2) Outlier detection on |delta_post_per_2x| (screening)
# ============================================================
decl_abs <- test_data %>%
  dplyr::filter(!is.na(delta_post_per_2x), delta_post_per_2x < 0) %>%
  dplyr::mutate(abs_decl = abs(delta_post_per_2x))

q1  <- stats::quantile(decl_abs$abs_decl, 0.25, na.rm = TRUE, names = FALSE)
q3  <- stats::quantile(decl_abs$abs_decl, 0.75, na.rm = TRUE, names = FALSE)
iqr <- q3 - q1
upper_fence <- q3 + 3 * iqr

island_rows <- decl_abs %>% dplyr::filter(abs_decl > upper_fence)

cat("\n--- Extreme outlier rows removed (3×IQR on |delta_post_per_2x|) ---\n")
print(island_rows %>% dplyr::select(iso3, country, gns_Global_group, delta_post_per_2x, abs_decl))

# remove by iso3 only (safe)
test_data_no_island <- test_data %>%
  dplyr::anti_join(island_rows %>% dplyr::select(iso3), by = "iso3")

# ============================================================
# 3) FIGURE PANELS
# ============================================================

# (a) EKC support (%)
p1 <- segmented_results_all_countries_log_income_gdppc_ppp %>%
  dplyr::filter(model_status == "OK",
                !is.na(gns_Global_group),
                gns_Global_group %in% c("Global North", "Global South")) %>%
  dplyr::mutate(
    gns_Global_group = factor(gns_Global_group,
                              levels = c("Global North", "Global South"))
  ) %>%
  dplyr::group_by(gns_Global_group) %>%
  dplyr::summarise(perc_support = mean(EKC_support == 1) * 100, .groups = "drop") %>%
  ggplot(aes(x = gns_Global_group, y = perc_support, fill = gns_Global_group)) +
  geom_col(color = "black", alpha = shared_alpha, width = 0.6) +
  geom_text(aes(label = paste0(round(perc_support, 1), "%")),
            vjust = -0.5, size = 4) +
  scale_fill_manual(values = gn_gs_colors) +
  labs(x = NULL, y = "EKC support (%)") +
  theme_classic() +
  theme(legend.position = "none",
        panel.grid = element_blank(),
        axis.text = element_text(size = 12, color = "black")) +
  theme_axes_only() +
  ylim(0, 75)

# (b) Breakpoint time-location
p2 <- ggplot(test_data_no_island, aes(x = gns_Global_group, y = P_time, fill = gns_Global_group)) +
  geom_violin(trim = FALSE, alpha = shared_alpha, colour = "black", linewidth = 0.35) +
  geom_boxplot(width = 0.15, outlier.shape = NA, fill = "white",
               colour = "black", linewidth = 0.35) +
  geom_jitter(width = 0.15, alpha = shared_alpha, size = 2) +
  scale_fill_manual(values = gn_gs_colors) +
  coord_cartesian(ylim = c(-0.4, 1.5)) +
  scale_y_continuous(labels = label_number(accuracy = 0.1)) +
  labs(x = NULL, y = "Breakpoint time-location (Pi)") +
  theme_classic() +
  theme(legend.position = "none",
        panel.grid = element_blank(),
        axis.text = element_text(size = 12, color = "black")) +
  theme_axes_only()

# (c) Breakpoint income
p3 <- ggplot(test_data_no_island, aes(x = gns_Global_group, y = log10(bp_income), fill = gns_Global_group)) +
  geom_violin(trim = FALSE, alpha = shared_alpha, colour = "black", linewidth = 0.35) +
  geom_boxplot(width = 0.15, outlier.shape = NA, fill = "white",
               colour = "black", linewidth = 0.35) +
  geom_jitter(width = 0.15, alpha = shared_alpha, size = 2) +
  scale_fill_manual(values = gn_gs_colors) +
  scale_y_continuous(labels = label_number(accuracy = 0.1)) +
  labs(x = NULL, y = "Breakpoint income (log10 GDP pc PPP)") +
  theme_classic() +
  theme(legend.position = "none",
        panel.grid = element_blank(),
        axis.text = element_text(size = 12, color = "black")) +
  theme_axes_only()

# (d) Post-break decline (NEGATIVE Δpost)
p4 <- test_data_no_island %>%
  dplyr::filter(!is.na(delta_post_per_2x), delta_post_per_2x < 0) %>%
  ggplot(aes(x = gns_Global_group, y = delta_post_per_2x, fill = gns_Global_group)) +
  geom_violin(trim = FALSE, alpha = shared_alpha, colour = "black", linewidth = 0.35) +
  geom_boxplot(width = 0.15, outlier.shape = NA, fill = "white",
               colour = "black", linewidth = 0.35) +
  geom_jitter(width = 0.15, alpha = shared_alpha, size = 2) +
  scale_fill_manual(values = gn_gs_colors) +
  labs(x = NULL, y = expression("Post-break decline ("*Delta["post"]*")")) +
  theme_classic() +
  theme(legend.position = "none",
        panel.grid = element_blank(),
        axis.text = element_text(size = 12, color = "black")) +
  theme_axes_only()

p1 <- add_panel_letter(p1, "(a)")
p2 <- add_panel_letter(p2, "(b)")
p3 <- add_panel_letter(p3, "(c)")
p4 <- add_panel_letter(p4, "(d)")

final_plot <- (p1 | p2) / (p3 | p4) +
  plot_layout(heights = unit(c(1, 1), "null"),
              widths  = unit(c(1, 1), "null")) &
  theme(plot.margin = margin(10, 10, 10, 10),
        axis.title.y = element_text(size = 13, margin = margin(r = 10)))

print(final_plot)
.save(final_plot, 'Fig_5', 8.9, 8.9, 600)

# ============================================================
# 4) WILCOXON TABLE (PRIMARY delta; NEGATIVE values)
# ============================================================
variables <- list(
  "Breakpoint income" = "bp_income",
  "Breakpoint timing" = "P_time",
  "Post-break decline (Δpost)" = "delta_post_per_2x"
)

results_list_no_island <- lapply(names(variables), function(var_name) {
  var_col <- variables[[var_name]]
  
  if (var_col == "delta_post_per_2x") {
    df_subset <- test_data_no_island %>%
      dplyr::filter(!is.na(delta_post_per_2x), delta_post_per_2x < 0) %>%
      dplyr::mutate(val_to_test = delta_post_per_2x)  # KEEP NEGATIVE
  } else {
    df_subset <- test_data_no_island %>%
      dplyr::filter(!is.na(.data[[var_col]])) %>%
      dplyr::mutate(val_to_test = .data[[var_col]])
  }
  
  if (dplyr::n_distinct(df_subset$gns_Global_group) < 2) {
    return(data.frame(
      Metric = var_name,
      GN_Median = NA_real_, GN_IQR = NA_real_,
      GS_Median = NA_real_, GS_IQR = NA_real_,
      HL_Shift = NA_real_, p_value = NA_real_
    ))
  }
  
  w_test <- wilcox.test(
    val_to_test ~ gns_Global_group,
    data = df_subset,
    conf.int = TRUE,
    exact = FALSE
  )
  
  stats_sum <- df_subset %>%
    dplyr::group_by(gns_Global_group) %>%
    dplyr::summarise(
      Median = median(val_to_test, na.rm = TRUE),
      IQR    = IQR(val_to_test, na.rm = TRUE),
      .groups = "drop"
    )
  
  GN_med <- stats_sum$Median[stats_sum$gns_Global_group == "Global North"]
  GN_iqr <- stats_sum$IQR[stats_sum$gns_Global_group == "Global North"]
  GS_med <- stats_sum$Median[stats_sum$gns_Global_group == "Global South"]
  GS_iqr <- stats_sum$IQR[stats_sum$gns_Global_group == "Global South"]
  
  data.frame(
    Metric    = var_name,
    GN_Median = GN_med,
    GN_IQR    = GN_iqr,
    GS_Median = GS_med,
    GS_IQR    = GS_iqr,
    HL_Shift  = unname(w_test$estimate),  # HL shift (GN − GS) on NEGATIVE scale
    p_value   = w_test$p.value
  )
})

summary_table_no_island <- do.call(rbind, results_list_no_island)

cat("\n\n--- Wilcoxon results (NO ISLAND; primary delta; negative) ---\n")
print(summary_table_no_island)

# ============================================================
# 5) Save figure (400 dpi PNG)
# ============================================================
# out_dir <- "results/"
# out_png <- file.path(out_dir, "Fig_5.png")
# 
# ggplot2::ggsave(
#   filename = out_png,
#   plot     = final_plot,
#   device   = "png",
#   width    = 8.9,
#   height   = 8.9,
#   units    = "in",
#   dpi      = 600,
#   bg       = "white"
# )