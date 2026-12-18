## This file contains, unchanged, the original plotting code of R/Fig_8FINAL.R;
## only the DATA objects are replaced (via 08_prelude.R) and saving is switched on. Deviations: see the "DEVIATION" comments.
.a <- commandArgs(FALSE); .sd <- dirname(sub("--file=","",.a[grep("--file=",.a)])); if(length(.sd)==0||.sd=="") .sd <- "."
source(file.path(.sd, "08_prelude.R"))
.save <- function(p, name, w, h, dpi = 600){ ggplot2::ggsave(file.path(OUTDIR, paste0(name, ".png")), p, width = w, height = h, units = "in", dpi = dpi, bg = "white")
  ggplot2::ggsave(file.path(OUTDIR, paste0(name, ".pdf")), p, width = w, height = h, units = "in", device = grDevices::cairo_pdf, bg = "white"); invisible(NULL) }
## =============================================================================
## RAW UNIVERSAL ROUTE (EKC countries only) — CLEAN + READABLE (FIXED)
## Fixes:
##  - EKC-only filtering from segmented results (bp_income = ψ anchor)
##  - avoids transmute(if(...)) length bugs
##  - avoids slice_sample(n = ...) "n must be constant" (uses base R sampling)
##  - dedup to iso3-year
##  - Iψ from raw data (log–log interpolation)
##  - X centered at 0:  log10(GDPpc) - log10(ψ)
##  - Y normalized at 1:  I / Iψ
##  - Plot: faint ALL points + highlighted trajectories + GAM curves + grey CI
## =============================================================================

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(stringr)
  library(ggplot2)
  library(scales)
  library(purrr)
  library(readr)
})

# ---------------------------
# 0) REQUIREMENTS + SETTINGS
# ---------------------------
stopifnot(exists("master_all_data"))

INCOME_VAR <- "gdp_pc_ppp_best"
Y_VAR      <- "landings_per_eez_km2"
YEAR_MIN   <- 1950
YEAR_MAX   <- 2023

custom_cols <- c("Global North" = "#0072B2",
                 "Global South" = "#D55E00")

set.seed(1)
N_HILITE_PER_GROUP <- 15

# y-axis visibility control (prevents "squeezed" inverted-U)
Y_UPPER_Q <- 0.995
Y_LOWER   <- 0.02

# OPTIONAL: for a much clearer master curve, set TRUE (recommended)
# this is still "centered"; it's just a log-ratio scale for readability
USE_LOG_RATIO <- TRUE

# ---------------------------
# 1) LOAD segmented results table (object OR file)
# ---------------------------
if (exists("segmented_results_all_countries_log_income_gdppc_ppp")) {
  res <- segmented_results_all_countries_log_income_gdppc_ppp
} else {
  f_try <- c(
    "/mnt/data/segmented_results_all_countries_LOGLOG_gdppc_ppp.txt",
    "segmented_results_all_countries_LOGLOG_gdppc_ppp.txt"
  )
  f <- f_try[file.exists(f_try)][1]
  if (is.na(f)) stop("Results table not found as object or file. Load it or set the path.")
  res <- readr::read_tsv(f, show_col_types = FALSE)
}

res <- res %>%
  dplyr::mutate(
    iso3 = stringr::str_to_upper(stringr::str_trim(as.character(iso3)))
  )

# helper: EKC_support can be 0/1, TRUE/FALSE, yes/no
is_ekc <- function(x){
  x0 <- tolower(trimws(as.character(x)))
  (suppressWarnings(as.numeric(x0)) == 1) | (x0 %in% c("true","yes","y","t"))
}

# ---------------------------
# 2) EKC-only table: iso3 + ψ (bp_income) + Group
# ---------------------------
# pull psi only from results (Group will be joined from master to avoid size bugs)
ekc_only <- res %>%
  dplyr::filter(
    !is.na(iso3),
    stringr::str_detect(iso3, "^[A-Z]{3}$"),
    !is.na(bp_income),
    suppressWarnings(as.numeric(bp_income)) > 0,
    is_ekc(EKC_support)
  ) %>%
  dplyr::transmute(
    iso3,
    psi_ppp = suppressWarnings(as.numeric(bp_income))
  ) %>%
  dplyr::distinct(iso3, .keep_all = TRUE) %>%
  dplyr::filter(is.finite(psi_ppp), psi_ppp > 0)

if (nrow(ekc_only) == 0) stop("No EKC-supported countries with bp_income were found.")

# add Group from master_all_data (most robust)
group_lut <- master_all_data %>%
  dplyr::mutate(iso3 = str_to_upper(str_trim(as.character(iso3)))) %>%
  dplyr::group_by(iso3) %>%
  dplyr::summarise(Group = dplyr::first(na.omit(as.character(gns_Global_group))),
                   .groups = "drop") %>%
  dplyr::filter(!is.na(Group))

ekc_only <- ekc_only %>%
  dplyr::left_join(group_lut, by = "iso3") %>%
  dplyr::filter(Group %in% names(custom_cols))

message("EKC countries with Group + psi: ", nrow(ekc_only))

# ---------------------------
# 3) BUILD iso3-year panel (dedup) from master_all_data
# ---------------------------
first_non_na_num <- function(x){
  v <- x[!is.na(x)]
  if (length(v) == 0) NA_real_ else suppressWarnings(as.numeric(v[1]))
}

panel <- master_all_data %>%
  dplyr::mutate(
    iso3 = str_to_upper(str_trim(as.character(iso3))),
    year = as.integer(year)
  ) %>%
  dplyr::filter(
    iso3 %in% ekc_only$iso3,
    year >= YEAR_MIN, year <= YEAR_MAX
  ) %>%
  dplyr::group_by(iso3, year) %>%
  dplyr::summarise(
    gdp = first_non_na_num(.data[[INCOME_VAR]]),
    I   = first_non_na_num(.data[[Y_VAR]]),
    .groups = "drop"
  ) %>%
  dplyr::filter(
    is.finite(gdp), gdp > 0,
    is.finite(I),   I > 0
  ) %>%
  dplyr::left_join(ekc_only, by = "iso3") %>%  # adds psi_ppp and Group
  dplyr::filter(!is.na(Group), is.finite(psi_ppp), psi_ppp > 0)

message("Country-year rows after cleaning: ", nrow(panel))

# ---------------------------
# 4) Iψ from RAW data (log–log interpolation within each country)
# ---------------------------
interp_Ipsi <- function(gdp, I, psi){
  x  <- log10(gdp)
  y  <- log10(I)
  xp <- log10(psi)
  
  ok <- is.finite(x) & is.finite(y)
  x <- x[ok]; y <- y[ok]
  if (length(x) < 4) return(NA_real_)
  
  # outside range → nearest observed point
  if (xp < min(x) || xp > max(x)) {
    idx <- which.min(abs(x - xp))
    return(as.numeric(10^y[idx]))
  }
  
  o <- order(x)
  yp <- approx(x[o], y[o], xout = xp, rule = 2)$y
  as.numeric(10^yp)
}

Ipsi_tbl <- panel %>%
  dplyr::group_by(iso3) %>%
  dplyr::summarise(
    Group   = dplyr::first(Group),
    psi_ppp = dplyr::first(psi_ppp),
    Ipsi    = interp_Ipsi(gdp, I, dplyr::first(psi_ppp)),
    .groups = "drop"
  ) %>%
  dplyr::filter(is.finite(Ipsi), Ipsi > 0)

message("Countries with valid Iψ: ", nrow(Ipsi_tbl))

# standardized coordinates
dat <- panel %>%
  dplyr::inner_join(Ipsi_tbl, by = c("iso3","Group","psi_ppp")) %>%
  dplyr::mutate(
    x     = log10(gdp) - log10(psi_ppp),  # centered at 0
    y_rel = I / Ipsi,                     # centered at 1
    y     = if (USE_LOG_RATIO) log(y_rel) else y_rel
  ) %>%
  dplyr::filter(is.finite(x), is.finite(y))

# consistent ordering (optional)
iso_order <- Ipsi_tbl %>%
  dplyr::arrange(psi_ppp) %>%
  dplyr::pull(iso3)

dat <- dat %>%
  dplyr::mutate(
    iso3  = factor(iso3, levels = iso_order),
    Group = factor(Group, levels = c("Global South","Global North"))
  )

# ---------------------------
# 5) Pick a readable subset of trajectories (per group) — BASE R (no slice_sample issues)
# ---------------------------
iso_by_group <- split(as.character(Ipsi_tbl$iso3), as.character(Ipsi_tbl$Group))

pick_one_group <- function(v){
  v <- unique(v)
  n_pick <- min(N_HILITE_PER_GROUP, length(v))
  if (n_pick <= 0) return(character(0))
  sample(v, n_pick, replace = FALSE)
}

iso_hilite <- unique(unlist(lapply(iso_by_group, pick_one_group), use.names = FALSE))

dat_hilite <- dat %>%
  dplyr::filter(as.character(iso3) %in% iso_hilite)

# ---------------------------
# 6) Y-limits so pattern isn't squeezed
# ---------------------------
if (USE_LOG_RATIO) {
  # on log-ratio scale, use robust quantiles
  y_upper <- as.numeric(stats::quantile(dat$y, probs = 0.99, na.rm = TRUE))
  y_lower <- as.numeric(stats::quantile(dat$y, probs = 0.01, na.rm = TRUE))
  if (!is.finite(y_upper)) y_upper <- max(dat$y, na.rm = TRUE)
  if (!is.finite(y_lower)) y_lower <- min(dat$y, na.rm = TRUE)
} else {
  y_upper <- as.numeric(stats::quantile(dat$y, probs = Y_UPPER_Q, na.rm = TRUE))
  if (!is.finite(y_upper) || y_upper <= 1) y_upper <- max(dat$y, na.rm = TRUE)
  y_lower <- Y_LOWER
}

# DEVIATION (b) requested: y axis with no data outside its range (the original clipped at the 1%-99% quantiles)
y_lower <- min(dat$y, na.rm = TRUE); y_upper <- max(dat$y, na.rm = TRUE)

# ---------------------------
# 7) PLOT
# ---------------------------
p <- ggplot() +
  
  # reference lines at the universal breakpoint
  geom_vline(xintercept = 0, linetype = "dashed", linewidth = 0.7, color = "grey55") +
  geom_hline(yintercept = if (USE_LOG_RATIO) 0 else 1,
             linetype = "dashed", linewidth = 0.7, color = "grey55") +
  
  # ALL points (very faint)
  geom_point(
    data = dat,
    aes(x = x, y = y, color = Group),
    alpha = 0.03, size = 0.6
  ) +
  
  # highlighted trajectories
  geom_path(
    data = dat_hilite %>% dplyr::arrange(iso3, year),
    aes(x = x, y = y, group = iso3, color = Group),
    alpha = 0.35, linewidth = 0.5
  ) +
  geom_point(
    data = dat_hilite,
    aes(x = x, y = y, color = Group),
    alpha = 0.25, size = 0.9
  ) +
  
  # group smooth curve + GREY 95% CI ribbon
  # geom_smooth(
  #   data = dat,
  #   aes(x = x, y = y, color = Group),
  #   fill = "grey70",     # ribbon color fixed to grey
  #   method = "gam",
  #   formula = y ~ s(x, k = 10),
  #   se = TRUE,
  #   linewidth = 1.2,
  #   alpha = 0.4
  # ) +
  
  scale_color_manual(values = custom_cols, name = "Global group") +
  
  labs(
    x = expression(paste("Distance to breakpoint:  ", log[10](GDPpc/psi))),
    y = expression(paste("Relative fishing intensity:  ", log[10](I/I[psi])))
  ) +
  
  coord_cartesian(ylim = c(y_lower, y_upper)) +
  theme_classic(base_size = 15) +
  theme(
    legend.position = "top",
    panel.grid.major = element_blank(),
    panel.grid.minor = element_blank(),
    axis.line  = element_line(linewidth = 0.25),
    axis.ticks = element_line(linewidth = 0.25),
    axis.ticks.length = unit(4, "pt")
  )

print(p)    

# save image PNG
ggsave(
  filename = file.path(OUTDIR, "Fig_8.png"),
  plot = p,
  width = 6.57,
  height = 5.44,
  units = "in",
  dpi = 600
)



ggsave(file.path(OUTDIR, "Fig_8.pdf"), plot = p, width = 6.57, height = 5.44, units = "in", device = grDevices::cairo_pdf, bg = "white")
