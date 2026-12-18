## 26_adjusted_test_power.R
## Power and size of the test of change in slope adjusted for autocorrelation (sup-t with parametric AR(1) resampling; 02_master_reanalysis.R),
## for each country with EKC support (FAO series):
##   alternative: series are simulated with the income, the autocorrelation and the deviation of the innovations of the country, around a broken line at its
##                estimated breakpoint. Power = fraction of simulations with p < 0.05. It is computed for two sizes of the change in slope:
##                (i) typical: the median of the change in slope estimated in the countries with EKC support, the same for all. It is the design power,
##                    which depends on the length of the series, the income range, the noise and the autocorrelation, and it is the one reported;
##                (ii) own: the change estimated in the same country. This is an observed power, a function of the p value of the country itself
##                    (Hoenig and Heisey, 2001, The American Statistician 55: 19-24), and it cannot explain the breakpoints not confirmed. It is kept as a record.
##   null:        the same around the straight line without breakpoint; size = fraction of simulations with p < 0.05 (it should be close to 0.05).
## The test functions are read from 02_master_reanalysis.R (same lines, without copying the code).
## Usage: Rscript scripts/26_adjusted_test_power.R [SIMS] [CORES]     (by default 200 simulations per country and scenario; B = 199 per test)
##      Rscript scripts/26_adjusted_test_power.R summary            (only the summary table, from the by country file already written)
## With 200 simulations and 8 cores it takes about 8 minutes.
args <- commandArgs(FALSE); sd0 <- dirname(sub("--file=", "", args[grep("--file=", args)])); if (length(sd0) == 0 || sd0 == "") sd0 <- "."
source(file.path(sd0, "00_config.R")); suppressMessages({library(dplyr); library(parallel)})
a <- commandArgs(TRUE); SIMS <- if (length(a) >= 1 && a[1] != "summary") as.integer(a[1]) else 200L; NC <- if (length(a) >= 2) as.integer(a[2]) else max(1L, detectCores() - 2L)
src <- readLines(file.path(sd0, "02_master_reanalysis.R")); i0 <- grep("^rho_co <- function", src); i1 <- grep("^## ---------- country fit", src) - 1
eval(parse(text = src[i0:i1]))                                        # rho_co, supt, ar_davies
res <- read.csv(file.path(DIR_RES, "FAOmar", "country_results.csv")); res <- res[res$status == "OK" & res$EKC_ci == 1 & !is.na(res$grp_UNCTAD), ]
pn <- read.csv(file.path(DIR_RES, "FAOmar", "used_panel.csv"))
DAJ <- median(res$ar_b2 - res$ar_b1, na.rm = TRUE)   # median of the change in slope that the adjusted test itself estimates in the same countries (for comparison)
DMED <- median(res$slope_post - res$slope_pre)      # typical change in slope (per unit of log10 income) among the countries with EKC support
one_country <- function(iso){ d <- pn[pn$iso3 == iso, ]; d <- d[order(d$year), ]; y <- d$y; x <- d$x; n <- length(y); grid <- quantile(x, seq(.15, .85, length.out = 25))
  set.seed(20260301 + match(iso, res$iso3)); r0 <- rho_co(y, x); ob <- supt(y, x, r0, grid)
  ## alternative: broken line at the sup-t breakpoint, fitted by generalized least squares with rho = r0
  h <- pmax(x - ob$psi, 0); X <- cbind(rep(1 - r0, n - 1), x[-1] - r0*x[-n], h[-1] - r0*h[-n]); fa <- lm.fit(X, y[-1] - r0*y[-n]); ba <- fa$coefficients; sa <- sd(fa$residuals)
  f0 <- lm.fit(X[, 1:2], y[-1] - r0*y[-n]); b0 <- f0$coefficients; s0 <- sd(f0$residuals)
  sim <- function(mu, sg){ u <- numeric(n); u[1] <- rnorm(1, 0, sg/sqrt(1 - r0^2)); for (t in 2:n) u[t] <- r0*u[t - 1] + rnorm(1, 0, sg); mu + u }
  pa <- replicate(SIMS, ar_davies(sim(ba[1] + ba[2]*x + ba[3]*h, sa), x, d$year, B = 199)$p)
  pt <- replicate(SIMS, ar_davies(sim(ba[1] + ba[2]*x + DMED*h, sa), x, d$year, B = 199)$p)        # typical change in slope
  p0 <- replicate(SIMS, ar_davies(sim(b0[1] + b0[2]*x, s0), x, d$year, B = 199)$p)
  data.frame(iso3 = iso, n = n, rho = r0, t_obs = ob$t, typical_power = mean(pt < .05, na.rm = TRUE), test_power = mean(pa < .05, na.rm = TRUE), test_size = mean(p0 < .05, na.rm = TRUE), sims = SIMS) }
fp <- file.path(DIR_RES, "tables", "TableS_adjusted_test_power_by_country.csv"); t0 <- Sys.time()
if (length(a) >= 1 && a[1] == "summary" && file.exists(fp)) { R <- read.csv(fp) } else {          # "summary": rebuilds only the summary table from the by country file
  L <- mclapply(res$iso3, one_country, mc.cores = NC, mc.set.seed = FALSE); R <- bind_rows(L)
  R <- merge(R, res[, c("iso3", "grp_UNCTAD", "ar_p", "EKC_AR")], by = "iso3"); write.csv(R, fp, row.names = FALSE) }
## distribution of the number confirmed if each country confirms with probability equal to its power (sum of independent Bernoulli, exact computation)
pbin_le <- function(p, k){ d <- 1; for (q in p) d <- c(d*(1 - q), 0) + c(0, d*q); sum(d[seq_len(k + 1)]) }
S <- bind_rows(R %>% mutate(grp_UNCTAD = "All"), R) %>% group_by(group = grp_UNCTAD) %>% summarise(countries = n(), typical_slope_change = DMED, median_change_adjusted_test = DAJ, median_typical_power = median(typical_power), typical_power_q1 = quantile(typical_power, .25),
  typical_power_q3 = quantile(typical_power, .75), countries_typical_power_above_0.8 = sum(typical_power >= .8), countries_typical_power_below_0.5 = sum(typical_power < .5),
  typical_power_confirmed = median(typical_power[ar_p < .05]), typical_power_not_confirmed = median(typical_power[ar_p >= .05]), rho_own_power_p_value = cor(test_power, ar_p, method = "spearman"), median_power = median(test_power), power_q1 = quantile(test_power, .25), power_q3 = quantile(test_power, .75),
  countries_power_above_0.8 = sum(test_power >= .8), countries_power_below_0.5 = sum(test_power < .5), median_size = median(test_size), mean_size = mean(test_size), median_rho = median(rho), observed_significant = sum(ar_p < .05),
  expected_significant = sum(test_power),                     # expected if each breakpoint were real and of the estimated size: sum of the powers
  prob_observed_or_fewer = pbin_le(test_power, sum(ar_p < .05)), .groups = "drop")   # probability of confirming the observed number or fewer in that scenario (independent tests)
write.csv(S, file.path(DIR_RES, "tables", "TableS_adjusted_test_power.csv"), row.names = FALSE); print(as.data.frame(S %>% mutate(across(where(is.numeric), ~round(.x, 3)))), row.names = FALSE)
cat("Minutes:", round(as.numeric(difftime(Sys.time(), t0, units = "mins")), 1), "\n")
