## 02: master script parametrized by series.  Usage:  Rscript 02_master_reanalysis.R FAO|SAU|FAOterr [B_BOOT]
## Same rules for all series. Model by country = LOG_v2: log10(intensity) ~ segmented(log10 GDPpc PPP), 1 breakpoint, initial psi = median.
args <- commandArgs(FALSE); sd <- dirname(sub("--file=","",args[grep("--file=",args)])); if(length(sd)==0||sd=="") sd<-"."
source(file.path(sd,"00_config.R"))
ca <- commandArgs(TRUE); SRC <- ifelse(length(ca)>=1, ca[1], "FAO"); BB <- ifelse(length(ca)>=2, as.integer(ca[2]), 2000L)
suppressMessages({library(dplyr);library(segmented);library(sandwich);library(lmtest)})
set.seed(20260301); DS <- file.path(DIR_RES, SRC); dir.create(DS, FALSE, TRUE)
panel <- read.csv(file.path(DIR_IN, paste0("panel_", SRC, ".csv"))); grp <- read.csv(file.path(DIR_IN, "groups_GN_GS.csv"))
MIN_N <- 12; MIN_RATIO <- 1.8; LOG2 <- log10(2)

## ---------- sup-t test with AR(1) prewhitening (Cochrane-Orcutt) and p-value by parametric AR(1) bootstrap ----------
rho_co <- function(y, x){ r <- 0; for(i in 1:3){ n <- length(y); ys <- y[-1]-r*y[-n]; xs <- x[-1]-r*x[-n]; cs <- rep(1-r, n-1)
  f <- lm.fit(cbind(cs, xs), ys); b <- f$coefficients; e <- y - b[1] - b[2]*x; r <- max(min(sum(e[-1]*e[-n])/sum(e[-n]^2), .95), -.5) }; r }
supt <- function(y, x, rho, grid){ n <- length(y); ys <- y[-1]-rho*y[-n]; xs <- x[-1]-rho*x[-n]; cs <- rep(1-rho, n-1); bt <- 0; out <- NULL
  for(g in grid){ h <- pmax(x-g, 0); hs <- h[-1]-rho*h[-n]; X <- cbind(cs, xs, hs); XtX <- crossprod(X); iv <- tryCatch(solve(XtX), error=function(e) NULL); if(is.null(iv)) next
    be <- iv %*% crossprod(X, ys); rs <- ys - X %*% be; s2 <- sum(rs^2)/(n-1-3); t <- abs(be[3]/sqrt(s2*iv[3,3]))
    if(is.finite(t) && t > bt){ bt <- t; out <- list(t = t, psi = g, b1 = be[2], b2 = be[2]+be[3]) } }
  if(is.null(out)) list(t = NA, psi = NA, b1 = NA, b2 = NA) else out }
ar_davies <- function(y, x, yr, B = 199){ o <- order(yr); y <- y[o]; x <- x[o]; n <- length(y); grid <- quantile(x, seq(.15, .85, length.out = 25))
  r0 <- rho_co(y, x); ob <- supt(y, x, r0, grid); if(is.na(ob$t)) return(list(p = NA, rho = r0, b1 = NA, b2 = NA, psi = NA))
  ys <- y[-1]-r0*y[-n]; xs <- x[-1]-r0*x[-n]; f <- lm.fit(cbind(rep(1-r0, n-1), xs), ys); a <- f$coefficients[1]; b <- f$coefficients[2]
  sg <- sd(f$residuals); ex <- 0
  for(i in 1:B){ u <- numeric(n); u[1] <- rnorm(1, 0, sg/sqrt(1-r0^2)); for(t in 2:n) u[t] <- r0*u[t-1] + rnorm(1, 0, sg)
    ysim <- a + b*x + u; rs <- rho_co(ysim, x); st <- supt(ysim, x, rs, grid)$t; if(is.finite(st) && st >= ob$t) ex <- ex + 1 }
  list(p = (1+ex)/(B+1), rho = r0, b1 = ob$b1, b2 = ob$b2, psi = ob$psi) }

## ---------- country fit ----------
fit_country <- function(d, zero_mode = "exclude", do_ar = TRUE){
  d <- d[is.finite(d$gdp_pc_ppp_best) & d$gdp_pc_ppp_best > 0 & !is.na(d$landings_t) & !is.na(d$eez_km2), ]
  nz <- sum(d$landings_t == 0); if(zero_mode == "exclude") d <- d[d$landings_t > 0, ] else if(nz > 0){ mp <- min(d$intensity[d$landings_t > 0])/2; d$intensity[d$landings_t == 0] <- mp }
  base <- data.frame(iso3 = d$iso3[1], n = nrow(d), n_zero = nz, status = "OK", stringsAsFactors = FALSE)
  if(nrow(d) == 0) return(NULL)
  d$x <- log10(d$gdp_pc_ppp_best); d$y <- log10(d$intensity); d <- d[order(d$x), ]
  ratio <- max(d$gdp_pc_ppp_best)/min(d$gdp_pc_ppp_best)
  if(nrow(d) < MIN_N || ratio < MIN_RATIO){ base$status <- "SKIP_insufficient_data"; return(list(row = base, data = d)) }
  m0 <- lm(y ~ x, d); ms <- tryCatch(segmented(m0, seg.Z = ~x, psi = median(d$x)), error = function(e) NULL)
  if(is.null(ms)){ base$status <- "FAIL_segmented"; return(list(row = base, data = d)) }
  ok <- !is.null(ms$psi) && all(c("Est.","St.Err") %in% colnames(ms$psi)) && is.finite(ms$psi[1,"Est."]) && is.finite(ms$psi[1,"St.Err"]) && all(is.finite(coef(ms)))
  if(!ok){ base$status <- "FAIL_nonconvergent"; return(list(row = base, data = d)) }
  dav <- tryCatch(davies.test(m0, seg.Z = ~x)$p.value, error = function(e) NA_real_)
  psi <- ms$psi[1,"Est."]; se <- ms$psi[1,"St.Err"]; bp <- 10^psi; ci <- 10^(psi + c(-1,1)*1.96*se)
  cf <- coef(ms); b1 <- unname(cf["x"]); b2 <- b1 + unname(cf[grep("^U1", names(cf))])
  r2 <- 1 - sum((d$y - fitted(ms))^2)/sum((d$y - mean(d$y))^2)
  ## confidence interval (95%) of the slope after the breakpoint (segmented::slope): separates decline from plateau
  sl <- tryCatch(slope(ms, conf.level = 0.95)$x, error = function(e) NULL); s2 <- if(!is.null(sl) && nrow(sl) >= 2) unname(sl[2, ]) else rep(NA_real_, 5)
  cl <- d[which.min(abs(d$gdp_pc_ppp_best - bp)), ]; by <- cl$year; ym <- range(d$year); Pt <- if(ym[2] > ym[1]) (by - ym[1])/(ym[2]-ym[1]) else NA
  dd <- d[!is.na(d$PC1), ]; if(nrow(dd) > 0){ k <- which.min(abs(dd$year - by)); pc <- dd$PC1[k]; pcy <- dd$year[k] } else { pc <- NA; pcy <- NA }
  inr <- ci[1] >= min(d$gdp_pc_ppp_best) && ci[2] <= max(d$gdp_pc_ppp_best)
  row <- cbind(base, data.frame(bp_income = bp, ci_lo = ci[1], ci_hi = ci[2], ci_in_range = inr, davies_p = dav, r2 = r2, P_i = mean(d$gdp_pc_ppp_best <= bp),
    P_time = Pt, bp_year = by, slope_pre = b1, slope_post = b2, delta_pre_per_2x = LOG2*b1, delta_post_per_2x = LOG2*b2, pct_post_per_2x = 100*(10^(LOG2*b2)-1),
    wgi_PC1_near_bp = pc, wgi_year_near_bp = pcy, bp_pre1996 = by < 1996, y_min = ym[1], y_max = ym[2],
    EKC_orig = as.integer(!is.na(dav) && dav < .05 && b1 > 0 && b2 < 0)))
  row$EKC_ci <- as.integer(row$EKC_orig == 1 && inr)
  row$slope_post_se <- s2[2]; row$slope_post_lo <- s2[4]; row$slope_post_hi <- s2[5]
  row$EKC_decline <- as.integer(row$EKC_ci == 1 && is.finite(s2[5]) && s2[5] < 0)   # EKC support with a slope after the breakpoint whose 95% CI excludes zero
  row$ar_p <- NA_real_; row$ar_rho <- NA_real_; row$ar_b1 <- NA_real_; row$ar_b2 <- NA_real_; row$EKC_AR <- NA_integer_
  if(do_ar){ a <- tryCatch(ar_davies(d$y, d$x, d$year, B = 199), error = function(e) NULL)
    if(!is.null(a)){ row$ar_p <- a$p; row$ar_rho <- a$rho; row$ar_b1 <- a$b1; row$ar_b2 <- a$b2
      row$EKC_AR <- as.integer(!is.na(a$p) && a$p < .05 && is.finite(a$b1) && a$b1 > 0 && a$b2 < 0 && inr) } }
  list(row = row, data = d) }

run_all <- function(zero_mode = "exclude", do_ar = TRUE){
  L <- lapply(split(panel, panel$iso3), function(d) fit_country(d, zero_mode, do_ar)); L <- L[!sapply(L, is.null)]
  rows <- bind_rows(lapply(L, `[[`, "row")); dat <- bind_rows(lapply(L, `[[`, "data")); list(rows = rows, data = dat) }

t0 <- Sys.time(); cat("== Series", SRC, "\n")
R1 <- run_all("exclude", TRUE); res <- R1$rows %>% left_join(grp, by = "iso3")
## refinement of AR p-values (B=199 only resolves p>=0.005, insufficient for BH): B=2999 for countries with ar_p<0.10
Dl <- split(R1$data, R1$data$iso3); ref <- which(res$status == "OK" & !is.na(res$ar_p) & res$ar_p < .10); cat("Refining AR p (B=2999) in", length(ref), "countries\n")
for(i in ref){ d <- Dl[[res$iso3[i]]]; a <- ar_davies(d$y, d$x, d$year, B = 2999); res$ar_p[i] <- a$p
  res$EKC_AR[i] <- as.integer(!is.na(a$p) && a$p < .05 && is.finite(a$b1) && a$b1 > 0 && a$b2 < 0 && res$ci_in_range[i]) }
ok <- res$status == "OK"
res$davies_bh <- NA_real_; res$davies_bh[ok] <- p.adjust(res$davies_p[ok], "BH"); res$ar_bh <- NA_real_; res$ar_bh[ok] <- p.adjust(res$ar_p[ok], "BH")
res$EKC_bh <- as.integer(ok & !is.na(res$davies_bh) & res$davies_bh < .05 & res$slope_pre > 0 & res$slope_post < 0 & res$ci_in_range)
res$EKC_AR_bh <- as.integer(ok & !is.na(res$ar_bh) & res$ar_bh < .05 & res$ar_b1 > 0 & res$ar_b2 < 0 & res$ci_in_range)
write.csv(res, file.path(DS, "country_results.csv"), row.names = FALSE)
write.csv(R1$data %>% dplyr::select(iso3, year, gdp_pc_ppp_best, landings_t, intensity, PC1, x, y), file.path(DS, "used_panel.csv"), row.names = FALSE)
cat("Time fit+AR:", format(Sys.time()-t0), "\n")
ek <- res %>% filter(ok) %>% summarise(n_OK = n(), Davies_p05 = sum(davies_p < .05, na.rm = TRUE), EKC_orig = sum(EKC_orig), EKC_ci = sum(EKC_ci), EKC_bh = sum(EKC_bh),
  AR_p05 = sum(ar_p < .05, na.rm = TRUE), EKC_AR = sum(EKC_AR, na.rm = TRUE), EKC_AR_bh = sum(EKC_AR_bh), median_rho = median(ar_rho, na.rm = TRUE))
write.csv(ek, file.path(DS, "EKC_autocorrelation_summary.csv"), row.names = FALSE); print(ek)
sup <- res %>% filter(ok, EKC_ci == 1) %>% summarise(n = n(), survive_AR = sum(EKC_AR == 1, na.rm = TRUE), survive_BH = sum(EKC_bh == 1), survive_AR_BH = sum(EKC_AR_bh == 1))
write.csv(sup, file.path(DS, "EKC_ci_survivors.csv"), row.names = FALSE); print(sup)

## ---------- zeros ----------
zc <- res$iso3[res$n_zero > 0]; cat("Countries with zeros (years with catch 0 and GDP):", length(zc), "\n")
if(length(zc) > 0){ pz <- panel[panel$iso3 %in% zc, ]; Lz <- lapply(split(pz, pz$iso3), function(d) fit_country(d, "half", FALSE)); rz <- bind_rows(lapply(Lz, `[[`, "row"))
  cz <- merge(res[res$iso3 %in% zc, c("iso3","n","n_zero","status","EKC_ci","delta_post_per_2x","bp_income")], rz[, c("iso3","n","status","EKC_ci","delta_post_per_2x","bp_income")], by = "iso3", suffixes = c("_excl","_half"))
  write.csv(cz, file.path(DS, "zeros_sensitivity.csv"), row.names = FALSE)
  cat("Zeros: EKC_ci changes in", sum(cz$EKC_ci_excl != cz$EKC_ci_half, na.rm = TRUE), "of", nrow(cz), "countries; |delta_post| changes >0.05 in", sum(abs(cz$delta_post_per_2x_excl - cz$delta_post_per_2x_half) > .05, na.rm = TRUE), "\n") }

## ---------- comparisons GN vs GS ----------
hl <- function(x, y) median(outer(x, y, "-"))
cmp1 <- function(x, y, m = c(.10,.15), B = BB, perm_B = 5000){
  x <- x[is.finite(x)]; y <- y[is.finite(y)]; if(length(x) < 4 || length(y) < 4) return(NULL)
  hb <- replicate(B, hl(sample(x, replace = TRUE), sample(y, replace = TRUE))); h <- hl(x, y); w <- suppressWarnings(wilcox.test(x, y, exact = FALSE))
  z <- c(x, y); nx <- length(x); obs <- median(x)-median(y); pp <- mean(abs(replicate(perm_B, { i <- sample(length(z), nx); median(z[i])-median(z[-i]) })) >= abs(obs))
  tost <- sapply(m, function(mm) max(mean(hb <= -mm), mean(hb >= mm), 1/B)); ci90 <- quantile(hb, c(.05,.95))
  data.frame(nGN = length(x), nGS = length(y), medGN = median(x), medGS = median(y), iqrGN = IQR(x), iqrGS = IQR(y), meanGN = mean(x), meanGS = mean(y), HL = h, HL_lo = unname(quantile(hb, .025)), HL_hi = unname(quantile(hb, .975)),
    p_wilcoxon = w$p.value, p_perm_median = pp, cliffs_delta = mean(outer(x, y, ">")) - mean(outer(x, y, "<")), HL90_lo = unname(ci90[1]), HL90_hi = unname(ci90[2]),
    TOST_p_m010 = unname(tost[1]), TOST_p_m015 = unname(tost[2]), equiv_m010 = (ci90[1] > -.10 & ci90[2] < .10), equiv_m015 = (ci90[1] > -.15 & ci90[2] < .15)) }
res$bp_log10 <- log10(res$bp_income)
gcols <- c(UNCTAD = "grp_UNCTAD", G77 = "grp_G77", WB = "grp_WB", UNCTAD_file = "grp_UNCTAD_file")   # UNCTAD_file: five European countries as in the file (Global South)
vars <- c(delta_post = "delta_post_per_2x", delta_pre = "delta_pre_per_2x", bp_log10 = "bp_log10", P_time = "P_time", slope_post = "slope_post")
OKd <- res %>% filter(status == "OK")
sets <- list(OK = OKd, EKC_ci = OKd %>% filter(EKC_ci == 1), EKC_AR = OKd %>% filter(EKC_AR == 1), EKC_bh = OKd %>% filter(EKC_bh == 1))
out <- list()
for(gn in names(gcols)) for(sn in names(sets)){ if(gn != "UNCTAD" && !sn %in% c("OK","EKC_ci")) next
  for(on in c("all", "without_absdelta_gt1")){ d <- sets[[sn]]; d$g <- d[[gcols[gn]]]; d <- d[!is.na(d$g), ]; if(on != "all") d <- d[abs(d$delta_post_per_2x) <= 1, ]
    for(v in names(vars)){ r <- cmp1(d[[vars[v]]][d$g == "Global North"], d[[vars[v]]][d$g == "Global South"]); if(!is.null(r)) out[[length(out)+1]] <- cbind(series = SRC, group = gn, country_set = sn, outliers = on, variable = v, r) } } }
CMP <- bind_rows(out); write.csv(CMP, file.path(DS, "comparison_GN_GS.csv"), row.names = FALSE)
cat("Time until comparisons:", format(Sys.time()-t0), "\n")
print(CMP %>% filter(group == "UNCTAD", variable == "delta_post") %>% dplyr::select(country_set, outliers, nGN, nGS, medGN, medGS, HL, HL_lo, HL_hi, p_wilcoxon, p_perm_median, TOST_p_m010, TOST_p_m015) %>% mutate(across(where(is.numeric), ~signif(., 3))))

## EKC frequency (Fisher) for each definition and each group
fr <- list(); for(gn in names(gcols)) for(def in c("EKC_orig","EKC_ci","EKC_bh","EKC_AR","EKC_AR_bh","EKC_decline")){ d <- OKd; d$g <- d[[gcols[gn]]]; d <- d[!is.na(d$g) & !is.na(d[[def]]), ]
  tb <- table(factor(d$g, c("Global North","Global South")), factor(d[[def]], c(0,1))); ft <- fisher.test(tb)
  fr[[length(fr)+1]] <- data.frame(series = SRC, group = gn, definition = def, GN_EKC = tb[1,2], GN_n = sum(tb[1,]), GS_EKC = tb[2,2], GS_n = sum(tb[2,]), pct_GN = 100*tb[1,2]/sum(tb[1,]), pct_GS = 100*tb[2,2]/sum(tb[2,]), fisher_p = ft$p.value, odds_ratio = unname(ft$estimate)) }
FR <- bind_rows(fr); write.csv(FR, file.path(DS, "EKC_frequency_fisher.csv"), row.names = FALSE); print(FR %>% filter(group == "UNCTAD") %>% mutate(across(where(is.numeric), ~signif(., 3))))

## changes of group classification among fitted countries
chg <- OKd %>% summarise(UNCTAD_vs_G77 = sum(grp_UNCTAD != grp_G77, na.rm = TRUE), UNCTAD_vs_WB = sum(grp_UNCTAD != grp_WB, na.rm = TRUE), G77_vs_WB = sum(grp_G77 != grp_WB, na.rm = TRUE), n = n())
write.csv(chg, file.path(DS, "group_changes_fitted_countries.csv"), row.names = FALSE)
write.csv(OKd %>% filter(grp_UNCTAD != grp_G77 | grp_UNCTAD != grp_WB) %>% dplyr::select(iso3, grp_UNCTAD, grp_G77, grp_WB, EKC_ci, delta_post_per_2x), file.path(DS, "countries_changing_group.csv"), row.names = FALSE)

## power (on the empirical EKC_ci shape, UNCTAD): true shift -> P(Wilcoxon p<.05)
d <- sets$EKC_ci; x <- d$delta_post_per_2x[d$grp_UNCTAD == "Global North"]; y <- d$delta_post_per_2x[d$grp_UNCTAD == "Global South"]
pw <- function(s, B = 1000) mean(replicate(B, suppressWarnings(wilcox.test(sample(x - median(x), replace = TRUE), sample(y - median(y), replace = TRUE) + s, exact = FALSE)$p.value) < .05))
shifts <- c(0, .05, .10, .15, .20, .25, .30, .40); PW <- data.frame(series = SRC, country_set = "EKC_ci", nGN = length(x), nGS = length(y), shift_GN_minus_GS = -shifts, test_power = sapply(shifts, pw))
write.csv(PW, file.path(DS, "delta_post_power.csv"), row.names = FALSE); print(PW)

## ---------- pooled model with interaction, without conditioning on EKC ----------
pooled <- function(gname, excl_big = FALSE){
  pr <- R1$data %>% inner_join(res %>% filter(status == "OK") %>% dplyr::select(iso3, bp_income, delta_post_per_2x, g = all_of(gname)), by = "iso3") %>% filter(!is.na(g))
  if(excl_big) pr <- pr %>% filter(abs(delta_post_per_2x) <= 1)
  pr <- pr %>% mutate(h = pmax(x - log10(bp_income), 0), GN = as.integer(g == "Global North"))
  Z <- pr %>% transmute(iso3, y, xN = x*GN, xS = x*(1-GN), hN = h*GN, hS = h*(1-GN))
  Zd <- Z %>% group_by(iso3) %>% mutate(across(c(y, xN, xS, hN, hS), ~ . - mean(.))) %>% ungroup()
  m <- lm(y ~ 0 + xN + xS + hN + hS, Zd); G <- n_distinct(Zd$iso3); V <- vcovCL(m, cluster = Zd$iso3, type = "HC1"); b <- coef(m)
  cN <- c(1,0,1,0); cS <- c(0,1,0,1); pN <- sum(cN*b); pS <- sum(cS*b); dif <- pN - pS; se <- sqrt(t(cN-cS) %*% V %*% (cN-cS)); tt <- dif/se
  data.frame(series = SRC, group = gname, outliers = ifelse(excl_big, "without_absdelta_gt1", "all"), countries = G, n_rows = nrow(Zd), slope_post_GN = pN, slope_post_GS = pS, diff_slope_post = dif,
    delta_post_GN = LOG2*pN, delta_post_GS = LOG2*pS, diff_delta_post = LOG2*dif, se_diff_delta = LOG2*as.numeric(se), p_cluster_t = 2*pt(-abs(tt), G-1),
    CI95_lo = LOG2*(dif - qt(.975, G-1)*as.numeric(se)), CI95_hi = LOG2*(dif + qt(.975, G-1)*as.numeric(se))) }
PO <- bind_rows(lapply(names(gcols), function(gn) bind_rows(pooled(unname(gcols[gn]), FALSE), pooled(unname(gcols[gn]), TRUE))))
write.csv(PO, file.path(DS, "pooled_interaction_model.csv"), row.names = FALSE); print(PO %>% mutate(across(where(is.numeric), ~signif(., 3))))

## ---------- second stage ----------
stage2 <- function(d, label, wls = FALSE){
  d <- d %>% filter(is.finite(wgi_PC1_near_bp), is.finite(bp_income)); if(nrow(d) < 8) return(NULL)
  d$lbp <- log10(d$bp_income); d$se <- (log10(d$ci_hi) - log10(d$ci_lo))/(2*1.96); d$w <- 1/d$se^2
  f <- if(wls) lm(lbp ~ wgi_PC1_near_bp, d, weights = w) else lm(lbp ~ wgi_PC1_near_bp, d); s <- summary(f); n <- nrow(d)
  hc <- coeftest(f, vcov. = vcovHC(f, "HC3")); ck <- cooks.distance(f); sw <- tryCatch(shapiro.test(rstandard(f))$p.value, error = function(e) NA)
  bpv <- tryCatch(bptest(f)$p.value, error = function(e) NA)
  bs <- NULL; if(!wls){ bs <- replicate(BB, { i <- sample(n, replace = TRUE); dd <- d[i, ]; if(length(unique(dd$wgi_PC1_near_bp)) < 3) c(NA, NA) else { ff <- lm(lbp ~ wgi_PC1_near_bp, dd); c(coef(ff)[2], summary(ff)$r.squared) } })
    bs_ci <- quantile(bs[1, ], c(.025, .975), na.rm = TRUE); r2ci <- quantile(bs[2, ], c(.025, .975), na.rm = TRUE) }
  data.frame(series = SRC, model = label, n = n, beta = coef(f)[2], se_HC3 = hc[2,2], p_HC3 = hc[2,4], p_classic = s$coefficients[2,4], intercept = coef(f)[1], R2 = s$r.squared, R2_adj = s$adj.r.squared,
    pct_per_unit = 100*(10^coef(f)[2]-1), boot_beta_lo = if(!wls) bs_ci[1] else NA, boot_beta_hi = if(!wls) bs_ci[2] else NA, boot_R2_lo = if(!wls) r2ci[1] else NA, boot_R2_hi = if(!wls) r2ci[2] else NA,
    cook_max = max(ck), cook_id = d$iso3[which.max(ck)], n_cook_gt_4n = sum(ck > 4/n), shapiro_p = sw, bp_test_p = bpv, resid_se = s$sigma, rstudent_max = max(abs(rstudent(f)))) }
S2 <- list(); base <- OKd %>% filter(EKC_ci == 1)
S2[[1]] <- stage2(base, "OLS_HC3_EKC_ci_all"); S2[[2]] <- stage2(base, "WLS_1/var_EKC_ci_all", TRUE)
S2[[3]] <- stage2(base %>% filter(!bp_pre1996), "OLS_HC3_EKC_ci_bp>=1996"); S2[[4]] <- stage2(base %>% filter(!bp_pre1996), "WLS_EKC_ci_bp>=1996", TRUE)
S2[[5]] <- stage2(OKd %>% filter(EKC_AR == 1), "OLS_HC3_EKC_AR"); S2[[6]] <- stage2(OKd %>% filter(EKC_bh == 1), "OLS_HC3_EKC_bh")
S2[[7]] <- stage2(base %>% filter(abs(delta_post_per_2x) <= 1), "OLS_HC3_EKC_ci_without_absdelta_gt1")
for(g in c("Global North","Global South")) S2[[length(S2)+1]] <- stage2(base %>% filter(grp_UNCTAD == g), paste0("OLS_HC3_within_", g))
S2 <- bind_rows(S2); write.csv(S2, file.path(DS, "second_stage.csv"), row.names = FALSE)
b2 <- base %>% filter(is.finite(wgi_PC1_near_bp)) %>% mutate(lbp = log10(bp_income)); fd <- lm(lbp ~ wgi_PC1_near_bp + grp_UNCTAD, b2); hd <- coeftest(fd, vcov. = vcovHC(fd, "HC3"))
fdf <- data.frame(series = SRC, term = rownames(hd), est = hd[,1], se_HC3 = hd[,2], p_HC3 = hd[,4], n = nrow(b2), R2 = summary(fd)$r.squared, R2_adj = summary(fd)$adj.r.squared)
write.csv(fdf, file.path(DS, "second_stage_with_group_dummy.csv"), row.names = FALSE)
write.csv(data.frame(iso3 = b2$iso3, grp = b2$grp_UNCTAD, bp_income = b2$bp_income, PC1 = b2$wgi_PC1_near_bp, bp_year = b2$bp_year, wgi_year = b2$wgi_year_near_bp, bp_pre1996 = b2$bp_pre1996, cook = cooks.distance(lm(lbp ~ wgi_PC1_near_bp, b2)), resid = resid(lm(lbp ~ wgi_PC1_near_bp, b2))),
  file.path(DS, "second_stage_residuals_cook.csv"), row.names = FALSE)
print(S2 %>% dplyr::select(model, n, beta, se_HC3, p_HC3, R2, R2_adj, pct_per_unit, cook_max, cook_id, shapiro_p, bp_test_p) %>% mutate(across(where(is.numeric), ~signif(., 3)))); print(fdf %>% mutate(across(where(is.numeric), ~signif(., 3))))
## basic diagnostics (png) of the OLS model
png(file.path(DIR_FIG, paste0("diag_second_stage_", SRC, ".png")), 900, 450); par(mfrow = c(1, 2)); fm <- lm(lbp ~ wgi_PC1_near_bp, b2); plot(fm, which = c(1, 4)); dev.off()
cat("Total time:", format(Sys.time()-t0), "\nSessionInfo segmented", as.character(packageVersion("segmented")), "\n")
