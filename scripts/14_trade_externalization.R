## 14_trade_externalization.R: imports/exports of fishery products (FAO, tonnes product weight, 1976-2019)
## by UNCTAD group and relative to the catch of the fleet (FAO marine). Descriptive: product weight != live weight.
args <- commandArgs(FALSE); sd <- dirname(sub("--file=","",args[grep("--file=",args)])); if(length(sd)==0||sd=="") sd<-"."
source(file.path(sd,"00_config.R")); suppressPackageStartupMessages({library(data.table); library(dplyr); library(countrycode)})
tr <- fread(P_TRADE, encoding = "UTF-8"); setnames(tr, 1:5, c("country","product","flow","unit_name","unit"))
yc <- grep("^\\[\\d{4}\\]$", names(tr), value = TRUE)
## exclude evident non-food/plant products (seaweeds, agar, sponges, corals, pearls, shells)
excl <- grepl("seaweed|agar|sponge|coral|pearl|shell.*(powder|waste)|ornamental", tr$product, ignore.case = TRUE)
cat("Products excluded (not fish):", length(unique(tr$product[excl])), "of", length(unique(tr$product)), "\n")
L <- melt(tr[!excl & flow %in% c("Imports","Exports")], id.vars = c("country","flow"), measure.vars = yc, variable.name = "year", value.name = "t")
L[, year := as.integer(gsub("\\[|\\]", "", year))]; L[, t := suppressWarnings(as.numeric(t))]
A <- L[, .(t = sum(t, na.rm = TRUE)), by = .(country, flow, year)]
A[, iso3 := countrycode(country, "country.name", "iso3c", warn = FALSE)]
cat("Countries without ISO3:", paste(unique(A$country[is.na(A$iso3)]), collapse = "; "), "\n")
W <- dcast(A[!is.na(iso3)], iso3 + year ~ flow, value.var = "t", fun.aggregate = sum); setnames(W, c("Imports","Exports"), c("imp","exp"))
g <- read.csv(file.path(DIR_IN, "groups_GN_GS.csv")); fa <- read.csv(file.path(DIR_IN, "panel_FAOmar.csv"))[, c("iso3","year","landings_t")]
W <- merge(merge(W, g[, c("iso3","grp_UNCTAD")], by = "iso3"), fa, by = c("iso3","year")); W <- W[W$year >= 1976 & W$year <= 2019, ]
W$net_imp <- W$imp - W$exp; write.csv(W, file.path(DIR_IN, "trade_country_year.csv"), row.names = FALSE)
W$dec <- floor(W$year/10)*10
ag <- W %>% group_by(grp_UNCTAD, dec) %>% summarise(years = n_distinct(year), imp_Mt_yr = sum(imp)/1e6/years, exp_Mt_yr = sum(exp)/1e6/years, net_imp_Mt_yr = sum(net_imp)/1e6/years,
     catch_Mt_yr = sum(landings_t, na.rm = TRUE)/1e6/years, .groups = "drop") %>% mutate(net_imp_over_catch = net_imp_Mt_yr/catch_Mt_yr, imp_over_catch = imp_Mt_yr/catch_Mt_yr)
print(as.data.frame(ag %>% mutate(across(where(is.numeric), ~round(.x, 2)))))
write.csv(ag, file.path(DIR_RES, "tables", "TRADE_by_group_decade.csv"), row.names = FALSE)
## EKC countries: ratio net imports/catch before and after the breakpoint (only breakpoints >= 1980 to have earlier data)
cr <- read.csv(file.path(DIR_RES, "FAOmar", "country_results.csv")); e <- cr[which(cr$EKC_ci == 1), c("iso3","grp_UNCTAD","bp_year","delta_post_per_2x")]
x <- merge(W, e[, c("iso3","bp_year","delta_post_per_2x")], by = "iso3") %>% mutate(per = ifelse(year < bp_year, "pre", "post")) %>% filter(!is.na(landings_t), landings_t > 0) %>% group_by(iso3, grp_UNCTAD, bp_year, delta_post_per_2x, per) %>%
  summarise(ratio = sum(net_imp)/sum(landings_t), imp_ratio = sum(imp)/sum(landings_t), n = n(), .groups = "drop")
xw <- reshape(as.data.frame(x), idvar = c("iso3","grp_UNCTAD","bp_year","delta_post_per_2x"), timevar = "per", direction = "wide"); xw <- xw[!is.na(xw$n.pre) & !is.na(xw$n.post) & xw$n.pre >= 4 & xw$n.post >= 4, ]
xw$d_ratio <- xw$ratio.post - xw$ratio.pre; xw$d_imp <- xw$imp_ratio.post - xw$imp_ratio.pre
for(gg in c("Global North","Global South")){ y <- xw[xw$grp_UNCTAD == gg, ]
  cat(gg, ": n =", nrow(y), "| median (net imports/catch) pre", round(median(y$ratio.pre), 2), "post", round(median(y$ratio.post), 2), "| median change", round(median(y$d_ratio), 2),
      " p (paired Wilcoxon) =", signif(wilcox.test(y$ratio.post, y$ratio.pre, paired = TRUE, exact = FALSE)$p.value, 2),
      "| imports/catch pre", round(median(y$imp_ratio.pre), 2), "post", round(median(y$imp_ratio.post), 2), "\n") }
cat("Spearman (EKC, all): delta_post vs change in net imports/catch:", round(cor(xw$delta_post_per_2x, xw$d_ratio, method = "s"), 2), " p =", signif(cor.test(xw$delta_post_per_2x, xw$d_ratio, method = "s", exact = FALSE)$p.value, 2), "n =", nrow(xw), "\n")
write.csv(xw, file.path(DIR_RES, "tables", "TRADE_pre_post_breakpoint_EKC.csv"), row.names = FALSE)
