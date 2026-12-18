## 04: replacement values for Table 1 (EKC_ci, UNCTAD) and Table 2 (countries), both in delta_post_per_2x (Eq. 4)
args <- commandArgs(FALSE); sd <- dirname(sub("--file=","",args[grep("--file=",args)])); if(length(sd)==0||sd=="") sd<-"."
source(file.path(sd,"00_config.R")); suppressMessages(library(dplyr)); set.seed(1)
hl <- function(x,y) median(outer(x,y,"-"))
T1 <- bind_rows(lapply(c("FAO","FAOmar","SAU"), function(s){ d <- read.csv(file.path(DIR_RES, s, "country_results.csv")) %>% filter(status=="OK", EKC_ci==1, !is.na(grp_UNCTAD))
  bind_rows(lapply(c(bp_income="bp_income", P_time="P_time", delta_post="delta_post_per_2x"), function(v){ x <- d[[v]][d$grp_UNCTAD=="Global North"]; y <- d[[v]][d$grp_UNCTAD=="Global South"]
    hb <- replicate(2000, hl(sample(x,replace=TRUE), sample(y,replace=TRUE))); data.frame(series=s, variable=v, nGN=length(x), nGS=length(y), medGN=median(x), iqrGN=IQR(x), medGS=median(y), iqrGS=IQR(y), HL=hl(x,y),
      HL_lo=quantile(hb,.025), HL_hi=quantile(hb,.975), p_wilcoxon=wilcox.test(x,y,exact=FALSE)$p.value, row.names=NULL) })) }))
write.csv(T1, file.path(DIR_RES, "Table1_replacement.csv"), row.names = FALSE); print(T1 %>% mutate(across(where(is.numeric), ~signif(.,4))))
iso <- read.csv(file.path(DIR_RES, "FAOmar", "examples_12_countries.csv"))$iso3   # example countries (24_review_sensitivities.R)
T2 <- bind_rows(lapply(c("FAO","FAOmar","SAU"), function(s) read.csv(file.path(DIR_RES, s, "country_results.csv")) %>% filter(iso3 %in% iso) %>%
  transmute(series=s, iso3, group=grp_UNCTAD, status, EKC_ci, bp_income=round(bp_income), delta_post_per_2x, slope_post, pct_post_per_2x, davies_p, ar_p, EKC_AR)))
write.csv(T2, file.path(DIR_RES, "Table2_replacement.csv"), row.names = FALSE); write.csv(T2, stdout(), row.names=FALSE)
## countries with |delta_post|>1 (a priori rule)
O <- bind_rows(lapply(c("FAO","FAOmar","SAU"), function(s) read.csv(file.path(DIR_RES, s, "country_results.csv")) %>% filter(status=="OK", abs(delta_post_per_2x)>1) %>% transmute(series=s, iso3, grp_UNCTAD, EKC_ci, delta_post_per_2x)))
write.csv(O, file.path(DIR_RES, "countries_absdelta_gt1.csv"), row.names = FALSE); print(table(O$series, O$EKC_ci))
