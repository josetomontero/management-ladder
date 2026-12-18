## Common utilities for figures/tables. PRIMARY series = FAOmar, sensitivity = SAU. Group = UNCTAD, EKC = EKC_ci.
args <- commandArgs(FALSE); sd0 <- dirname(sub("--file=","",args[grep("--file=",args)])); if(length(sd0)==0||sd0=="") sd0<-"."
source(file.path(sd0,"00_config.R"))
suppressMessages({library(dplyr);library(tidyr);library(ggplot2);library(scales);library(patchwork);library(ggrepel);library(segmented);library(sandwich);library(lmtest);library(countrycode)})
select <- dplyr::select; slice <- dplyr::slice
MAIN <- "FAOmar"; SENS <- "SAU"
COL <- c("Global North" = "#0072B2", "Global South" = "#D55E00"); COL_W <- "grey25"
TRAJ_COLS <- c("EKC (supported)"="#08306b","EKC-shaped*"="#2166ac","Monotone increase"="#d73027","U-shape"="#f4a582","Monotone decrease"="#4dac26")
TRAJ_ORDER <- names(TRAJ_COLS)
theme_ms <- function(bs = 11) theme_bw(base_size = bs) + theme(panel.grid = element_blank(), strip.background = element_blank(), strip.text = element_text(face = "plain", size = bs - 2),
  legend.key = element_blank(), legend.background = element_blank(), plot.title = element_text(face = "plain", size = bs + 1), axis.text = element_text(colour = "black"))
## consistent axes
GDP_LAB <- "GDP per capita, PPP (USD, log10 scale)"; INT_LAB <- expression("Fishing pressure (t km"^-2*" yr"^-1*", log10 scale)")
sx_gdp <- function(lim = NULL, ...) scale_x_log10(breaks = c(300, 1e3, 3e3, 1e4, 3e4, 1e5, 3e5), labels = label_comma(), limits = lim, guide = guide_axis(minor.ticks = TRUE), ...)
sy_gdp <- function(lim = NULL, ...) scale_y_log10(breaks = c(300, 1e3, 3e3, 1e4, 3e4, 1e5, 3e5), labels = label_comma(), limits = lim, guide = guide_axis(minor.ticks = TRUE), ...)
sy_int <- function(lim = NULL, ...) scale_y_log10(breaks = sort(c(outer(c(1, 3), 10^(-5:3)))), labels = label_number(accuracy = 0.00001, drop0trailing = TRUE, big.mark = ","), limits = lim, guide = guide_axis(minor.ticks = TRUE), ...)
sx_int <- function(lim = NULL, ...) scale_x_log10(breaks = sort(c(outer(c(1, 3), 10^(-5:3)))), labels = label_number(accuracy = 0.00001, drop0trailing = TRUE, big.mark = ","), limits = lim, guide = guide_axis(minor.ticks = TRUE), ...)
save_fig <- function(p, name, w, h){ ggsave(file.path(DIR_FIG, paste0(name, ".png")), p, width = w, height = h, dpi = 300, device = ragg::agg_png, bg = "white")
  ggsave(file.path(DIR_FIG, paste0(name, ".pdf")), p, width = w, height = h, device = cairo_pdf, bg = "white"); invisible(name) }
## data
nm <- function(iso) countrycode(iso, "iso3c", "country.name", warn = FALSE)
load_src <- function(src){ r <- read.csv(file.path(DIR_RES, src, "country_results.csv")); r$country <- nm(r$iso3)
  r$country[r$iso3 == "TWN"] <- "Taiwan"; r$group <- r$grp_UNCTAD; r$group <- factor(r$group, c("Global North","Global South")); r }
load_panel <- function(src) read.csv(file.path(DIR_RES, src, "used_panel.csv"))
trajectory <- function(b1, b2, ekc) ifelse(ekc == 1, "EKC (supported)", ifelse(b1 > 0 & b2 < 0, "EKC-shaped*", ifelse(b1 > 0 & b2 >= 0, "Monotone increase", ifelse(b1 <= 0 & b2 > 0, "U-shape", "Monotone decrease"))))
add_traj <- function(r){ r$trajectory <- factor(ifelse(r$status == "OK", trajectory(r$slope_pre, r$slope_post, r$EKC_ci), NA), TRAJ_ORDER); r }
## refit identical to the master script (for fitted curves), checked against country_results.csv
refit <- function(iso, pan, res){ d <- pan[pan$iso3 == iso, ]; d <- d[order(d$x), ]; m0 <- lm(y ~ x, d); ms <- segmented(m0, seg.Z = ~x, psi = median(d$x))
  bp <- 10^ms$psi[1, "Est."]; chk <- res$bp_income[res$iso3 == iso]; if(abs(bp/chk - 1) > 1e-6) warning("bp differs for ", iso, ": ", bp, " vs ", chk)
  list(d = d, ms = ms, bp = bp) }
fit_curve <- function(rf, n = 200){ g <- seq(min(rf$d$x), max(rf$d$x), length.out = n); data.frame(x = 10^g, y = 10^as.numeric(predict(rf$ms, data.frame(x = g)))) }
tag <- function(p, l) p + labs(tag = l) + theme(plot.tag = element_text(face = "plain", size = 13))
