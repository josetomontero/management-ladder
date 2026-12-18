# NUMBERS FOR THE TEXT

Primary series FAOmar (FAO marine areas only), UNCTAD group, EKC = EKC_ci; SAU in parentheses. All [V] = computed by the scripts of `scripts/` from `results/<series>/country_results.csv`. delta_post = log10(2) x slope post (log10 of intensity per doubling of GDPpc); pct = 100(10^delta - 1).

## 1. UNCTAD classification and countries analysed [V]

- Countries in UNCTAD_GN_GS.txt: 224 (GN 49, GS 175).
- Countries with an estimated model (status OK, n>=12 and income ratio>=1.8): GN 37 (37), GS 107 (108); total 144 (145).
- Countries with data (catch>0, GDP, EEZ) before filtering: 149 (149); countries without an UNCTAD group assigned in the data: 1 (ESH).

## 2. EKC (EKC_ci) by group [V]

- EKC_ci: GN 24/37 = 64.9% (23/37 = 62.2%); GS 23/107 = 21.5% (30/108 = 27.8%); Fisher p = 3.4e-06 (3.1e-04); OR = 0.151 (0.237).
- EKC_orig: GN 24/37 = 64.9% (23/37 = 62.2%); GS 24/107 = 22.4% (31/108 = 28.7%); Fisher p = 5.1e-06 (3.9e-04); OR = 0.159 (0.248).
- EKC_bh: GN 24/37 = 64.9% (23/37 = 62.2%); GS 22/107 = 20.6% (29/108 = 26.9%); Fisher p = 2.6e-06 (2.6e-04); OR = 0.143 (0.226).
- Total EKC_ci: 47 (53).

## 3. Trajectory classification of the non-EKC countries (same rule as FIgure_S3_&_S4.R) [V]

- Global North (n non-EKC = 13 (14)): EKC-shaped* 0 (2); Monotone increase 5 (3); U-shape 5 (3); Monotone decrease 3 (6).
- Global South (n non-EKC = 84 (78)): EKC-shaped* 10 (10); Monotone increase 45 (41); U-shape 29 (26); Monotone decrease 0 (1).
- Rule: EKC-shaped* = slope pre>0 and post<0 without support (Davies p>=0.05 or CI outside the range); Monotone increase = pre>0, post>=0; U-shape = pre<=0, post>0; Monotone decrease = pre<=0, post<=0.

## 4. China and India [V]

- China (CHN): group Global South (Global South); type Monotone increase (Monotone increase); EKC_ci 0 (0); slope pre 1.359 (1.256); slope post 0.077 (0.166); delta_post 0.023 (0.050); Davies p 5.7e-18 (1.5e-15); bp 4273 (4501) USD; n years 68 (68).
- India (IND): group Global South (Global South); type Monotone increase (Monotone increase); EKC_ci 0 (0); slope pre 2.429 (2.161); slope post 0.234 (0.353); delta_post 0.070 (0.106); Davies p 1.6e-08 (2.8e-07); bp 1806 (1816) USD; n years 70 (70).

## 5. Global trajectory and by group (Fig_2; ratio of sums; FAOmar; results/tables/Fig2_text_summary.csv, written by 24_review_sensitivities.R) [V]

- **All countries**: 1950 (n countries 49): intensity 0.160 t/km2/year, GDPpc 4829 USD; maximum 0.620 t/km2/year in 1989 with GDPpc 8001 USD; 2019 (n countries 148): intensity 0.572 (92% of the maximum), GDPpc 16843 USD.
  - Plateau (years with intensity >= 90% of the maximum): since 1986, GDPpc 7434-16843 USD.
- **Global North**: 1950 (n countries 21): intensity 0.188 t/km2/year, GDPpc 8909 USD; maximum 0.512 t/km2/year in 1988 with GDPpc 26299 USD; 2019 (n countries 37): intensity 0.330 (65% of the maximum), GDPpc 45927 USD.
  - Plateau (years with intensity >= 90% of the maximum): since 1983, GDPpc 21999-28045 USD.
- **Global South**: 1950 (n countries 28): intensity 0.083 t/km2/year, GDPpc 1655 USD; maximum 0.874 t/km2/year in 2018 with GDPpc 10449 USD; 2019 (n countries 111): intensity 0.834 (95% of the maximum), GDPpc 10565 USD.
  - Plateau (years with intensity >= 90% of the maximum): since 1989, GDPpc 3278-10565 USD.
- The composition of the panel by year and the balanced panels are in results/tables/ (Table S2j of the supplement).

## 6. Table 1 (EKC_ci, UNCTAD): median (IQR) GN | GS; HL; p [V]

- bp_income: GN 21409 (13490) (24088 (12076)) | GS 6507 (6026) (6920 (9033)); HL 14676 [9816, 20924] (14902 [9649, 20056]); Wilcoxon p 1.8e-05 (2.8e-05); n GN/GS 24/23 (23/30).
- P_time: GN 0.536 (0.333) (0.536 (0.319)) | GS 0.552 (0.262) (0.519 (0.302)); HL -0.058 [-0.208, 0.054] (0.007 [-0.098, 0.115]); Wilcoxon p 0.287 (0.936); n GN/GS 24/23 (23/30).
- delta_post_per_2x: GN -0.350 (0.343) (-0.371 (0.535)) | GS -0.181 (0.315) (-0.192 (0.324)); HL -0.128 [-0.278, 0.014] (-0.172 [-0.368, -0.034]); Wilcoxon p 0.091 (0.013); n GN/GS 24/23 (23/30).
- delta_post, set EKC_ci, outliers all: n 24/23 (23/30); medians -0.350 vs -0.181 (-0.371 vs -0.192); HL -0.128 [-0.287, 0.007] (-0.172 [-0.361, -0.034]); Wilcoxon p 0.091 (0.013); permutation p 0.105 (0.045); TOST p (+-0.10 / +-0.15) 0.600/0.354 (0.825/0.590); equivalence CI90 +-0.10: FALSE (FALSE). (margins = convention)
- delta_post, set EKC_ci, outliers without_absdelta_gt1: n 23/22 (20/29); medians -0.340 vs -0.180 (-0.307 vs -0.183); HL -0.128 [-0.278, 0.005] (-0.129 [-0.265, -0.019]); Wilcoxon p 0.071 (0.035); permutation p 0.102 (0.192); TOST p (+-0.10 / +-0.15) 0.630/0.379 (0.667/0.353); equivalence CI90 +-0.10: FALSE (FALSE). (margins = convention)
- delta_post, set OK, outliers all: n 37/107 (37/108); medians -0.242 vs 0.149 (-0.240 vs 0.082); HL -0.453 [-0.661, -0.276] (-0.406 [-0.605, -0.261]); Wilcoxon p 2.2e-06 (3.3e-07); permutation p 2.0e-04 (0.0e+00); TOST p (+-0.10 / +-0.15) 1.000/1.000 (1.000/1.000); equivalence CI90 +-0.10: FALSE (FALSE). (margins = convention)
- delta_post, set OK, outliers without_absdelta_gt1: n 34/86 (33/95); medians -0.171 vs 0.111 (-0.190 vs 0.058); HL -0.308 [-0.444, -0.172] (-0.285 [-0.425, -0.174]); Wilcoxon p 5.4e-05 (1.3e-05); permutation p 0.0e+00 (0.0e+00); TOST p (+-0.10 / +-0.15) 0.997/0.991 (1.000/0.991); equivalence CI90 +-0.10: FALSE (FALSE). (margins = convention)
- Pooled model with interaction (all OK, country FE, clustered by country): delta_post GN -0.167 (-0.249), GS 0.210 (0.147); difference -0.376 [-0.532, -0.221], p=4.3e-06 (-0.396 [-0.526, -0.266], p=1.4e-08).
- Power (EKC_ci) for a GN-GS shift of -0.10 / -0.15 / -0.20: 0.11 / 0.30 / 0.58 (0.27 / 0.57 / 0.79).
- delta_pre (EKC_ci): medians GN|GS 0.275|0.877 (0.257|0.568); HL -0.449 (-0.275); p 9.4e-04 (0.004).
- slope_post (EKC_ci): medians GN|GS -1.164|-0.600 (-1.231|-0.637); HL -0.425 (-0.572); p 0.091 (0.013).

## 7. The 12 countries (Table 2 / Fig_4) [V]

- FAOmar:
  - Portugal (PRT, Global North): bp 5003 USD; delta_post -0.177 (-33.5% per doubling); Davies p 2.9e-10; p-AR 0.830.
  - Germany (DEU, Global North): bp 13838 USD; delta_post -0.368 (-57.1% per doubling); Davies p 1.6e-10; p-AR 0.220.
  - Israel (ISR, Global North): bp 16790 USD; delta_post -0.890 (-87.1% per doubling); Davies p 1.3e-28; p-AR 0.005.
  - Ireland (IRL, Global North): bp 21893 USD; delta_post -0.090 (-18.7% per doubling); Davies p 1.9e-27; p-AR 0.395.
  - Japan (JPN, Global North): bp 27273 USD; delta_post -0.948 (-88.7% per doubling); Davies p 2.4e-37; p-AR 0.000.
  - Iceland (ISL, Global North): bp 39552 USD; delta_post -0.360 (-56.4% per doubling); Davies p 8.2e-09; p-AR 0.035.
  - Brazil (BRA, Global South): bp 4499 USD; delta_post -0.050 (-10.8% per doubling); Davies p 9.1e-28; p-AR 0.041.
  - Thailand (THA, Global South): bp 4505 USD; delta_post -0.181 (-34.0% per doubling); Davies p 3.1e-26; p-AR 0.065.
  - South Africa (ZAF, Global South): bp 7502 USD; delta_post -0.434 (-63.2% per doubling); Davies p 2.5e-06; p-AR 0.780.
  - Costa Rica (CRI, Global South): bp 8180 USD; delta_post -0.141 (-27.7% per doubling); Davies p 9.7e-24; p-AR 0.355.
  - Uruguay (URY, Global South): bp 10097 USD; delta_post -0.322 (-52.4% per doubling); Davies p 2.7e-13; p-AR 0.410.
  - Singapore (SGP, Global South): bp 16299 USD; delta_post -0.476 (-66.5% per doubling); Davies p 2.6e-22; p-AR 0.480.
- SAU:
  - Romania (ROU, Global North): bp 5101 USD; delta_post -0.799 (-84.1% per doubling); Davies p 1.8e-14; p-AR 0.525.
  - Spain (ESP, Global North): bp 14256 USD; delta_post -0.240 (-42.5% per doubling); Davies p 8.3e-42; p-AR 0.160.
  - Greece (GRC, Global North): bp 19981 USD; delta_post -0.238 (-42.3% per doubling); Davies p 1.9e-08; p-AR 0.760.
  - Malta (MLT, Global North): bp 24465 USD; delta_post -1.097 (-92.0% per doubling); Davies p 1.2e-17; p-AR 0.525.
  - Australia (AUS, Global North): bp 28788 USD; delta_post -0.157 (-30.3% per doubling); Davies p 1.7e-29; p-AR 0.670.
  - Netherlands (NLD, Global North): bp 42442 USD; delta_post -0.401 (-60.3% per doubling); Davies p 1.4e-04; p-AR 0.810.
  - Brazil (BRA, Global South): bp 3925 USD; delta_post -0.049 (-10.7% per doubling); Davies p 3.2e-28; p-AR 0.021.
  - Colombia (COL, Global South): bp 4301 USD; delta_post -0.201 (-37.1% per doubling); Davies p 2.7e-09; p-AR 0.825.
  - Thailand (THA, Global South): bp 6669 USD; delta_post -0.314 (-51.5% per doubling); Davies p 4.5e-34; p-AR 0.002.
  - South Africa (ZAF, Global South): bp 7493 USD; delta_post -0.711 (-80.5% per doubling); Davies p 7.3e-06; p-AR 0.705.
  - Mauritius (MUS, Global South): bp 12197 USD; delta_post -0.219 (-39.6% per doubling); Davies p 2.4e-11; p-AR 0.180.
  - Singapore (SGP, Global South): bp 16185 USD; delta_post -0.353 (-55.6% per doubling); Davies p 3.9e-22; p-AR 0.435.
- The 12 countries of the manuscript remain EKC_ci in FAOmar and in SAU: there were no substitutions [V].

## 8. EKC_ci countries by group [V]

- Global North FAOmar (24): AUS, CAN, CYP, DEU, DNK, ESP, FRA, GBR, GRC, IRL, ISL, ISR, ITA, JPN, KOR, LTU, LVA, NLD, NOR, NZL, PRT, ROU, SWE, USA
- Global North SAU (23): AUS, CAN, CYP, DEU, DNK, ESP, FRA, GRC, IRL, ISL, ISR, ITA, JPN, KOR, LVA, MLT, NLD, NOR, PRT, ROU, SVN, SWE, USA
- Global South FAOmar (23): ARE, ARG, BRA, CRI, DOM, EGY, FJI, HND, KWT, LBR, MDV, MUS, PAK, PER, SGP, TGO, THA, TON, TUR, URY, VUT, YEM, ZAF
- Global South SAU (30): ARE, BRA, BRN, CHL, CIV, COL, CRI, DOM, ECU, EGY, GAB, GIN, HND, IRN, KWT, LBY, MDV, MUS, PAK, PER, SGP, THA, TTO, TUR, TWN, URY, VUT, WSM, YEM, ZAF

## 9. Countries with |delta_post| > 1 (a priori rule) [V]

- FAOmar (n = 24; EKC_ci = 2): BLZ 3.69; COD 1.99; CYP* -2.48; FSM 2.77; GHA 1.35; GIN -1.84; GNB 6.35; KEN 1.29; KIR 1.23; KNA 1.67; MOZ 1.91; MRT -9.87; NAM 2.14; NRU -1.22; PLW 8.28; PSE 1.03; SLB 1.42; SLE 1.17; STP 1.70; SVN -2.19; SYC 1.49; UKR -1.86; VCT -7.72; VUT* -1.84  (* = EKC_ci)
- SAU (n = 17; EKC_ci = 4): BLZ 2.76; CYP* -1.22; DMA 1.58; FSM 2.77; GHA 1.09; KIR 1.01; KNA 5.89; LCA -1.25; MLT* -1.10; MRT -5.22; NAM 1.27; PLW 3.59; SLB 1.65; SVN* -4.81; UKR -3.40; VCT 2.21; VUT* -1.05  (* = EKC_ci)
- Correction of a previous attribution [V]: the value -7.72 that the manuscript assigns to 'St. Vincent & the Grenadines' belongs to VCT (Saint Vincent and the Grenadines), not to SVN (Slovenia): VCT delta_post FAOmar = -7.723 (EKC_ci = 0; SAU: 2.206, EKC_ci = 0). With the rule |delta_post|>1 VCT is flagged in FAOmar.

## 10. Second stage: log10(bp_income) ~ WGI PC1 [V]

- OLS_HC3_EKC_ci_all: n 47 (53); beta 0.152 (0.119); SE HC3 0.017 (0.021); p 1.9e-11 (6.7e-07); R2 0.58 (0.34) (adj 0.57 (0.33)); +42.0 (31.5)% per unit of PC1; CI95 bootstrap by country beta [0.119, 0.184] ([0.080, 0.157]); Cook max 0.14 ARE (0.23 LBY); Shapiro p 0.026 (0.023); Breusch-Pagan p 0.628 (0.340).
- WLS_1/var_EKC_ci_all: n 47 (53); beta 0.188 (0.153); SE HC3 0.021 (0.016); p 1.2e-11 (1.2e-12); R2 0.74 (0.53) (adj 0.74 (0.52)); +54.1 (42.2)% per unit of PC1; Cook max 0.69 TGO (0.36 WSM); Shapiro p 0.001 (0.001); Breusch-Pagan p 0.000 (0.000).
- OLS_HC3_EKC_ci_bp>=1996: n 16 (17); beta 0.176 (0.118); SE HC3 0.027 (0.032); p 1.7e-05 (0.002); R2 0.74 (0.37) (adj 0.72 (0.33)); +49.9 (31.2)% per unit of PC1; CI95 bootstrap by country beta [0.135, 0.225] ([0.060, 0.174]); Cook max 0.24 YEM (0.25 LBY); Shapiro p 0.076 (0.119); Breusch-Pagan p 0.173 (0.482).
- WLS_EKC_ci_bp>=1996: n 16 (17); beta 0.204 (0.138); SE HC3 0.034 (0.062); p 3.5e-05 (0.041); R2 0.80 (0.28) (adj 0.79 (0.23)); +60.0 (37.5)% per unit of PC1; Cook max 1.07 TGO (1.26 WSM); Shapiro p 0.127 (0.001); Breusch-Pagan p 0.000 (0.000).
- OLS_HC3_EKC_ci_without_absdelta_gt1: n 45 (49); beta 0.149 (0.115); SE HC3 0.017 (0.021); p 5.0e-11 (1.8e-06); R2 0.59 (0.34) (adj 0.58 (0.33)); +41.0 (30.2)% per unit of PC1; CI95 bootstrap by country beta [0.117, 0.183] ([0.075, 0.153]); Cook max 0.16 ARE (0.22 LBY); Shapiro p 0.011 (0.010); Breusch-Pagan p 0.658 (0.407).
- OLS_HC3_within_Global North: n 24 (23); beta 0.121 (0.124); SE HC3 0.043 (0.045); p 0.009 (0.011); R2 0.29 (0.33) (adj 0.26 (0.30)); +32.2 (33.1)% per unit of PC1; CI95 bootstrap by country beta [0.029, 0.177] ([0.039, 0.182]); Cook max 0.35 ROU (0.48 ROU); Shapiro p 0.018 (0.012); Breusch-Pagan p 0.817 (0.986).
- OLS_HC3_within_Global South: n 23 (30); beta 0.151 (0.078); SE HC3 0.041 (0.041); p 0.001 (0.068); R2 0.36 (0.09) (adj 0.33 (0.06)); +41.7 (19.6)% per unit of PC1; CI95 bootstrap by country beta [0.089, 0.250] ([-0.001, 0.163]); Cook max 0.36 ARE (0.23 ARE); Shapiro p 0.023 (0.006); Breusch-Pagan p 0.523 (0.611).
- OLS_HC3_EKC_AR: n 8 (8); beta 0.134 (0.172); SE HC3 0.110 (0.050); p 0.269 (0.014); R2 0.38 (0.69) (adj 0.27 (0.64)); +36.3 (48.6)% per unit of PC1; CI95 bootstrap by country beta [-0.022, 0.290] ([0.071, 0.244]); Cook max 0.65 BRA (0.52 NOR); Shapiro p 0.211 (0.460); Breusch-Pagan p 0.151 (0.983).
- With group dummy (OLS HC3): beta WGI 0.141 (0.090) (p 6.8e-06 (0.008)); GS effect -0.066 (-0.174) (p 0.629 (0.227)); R2 0.58 (0.36).
- Breakpoints before 1996 among the EKC with PC1 (FAOmar): 31 of 47 (PC1 extrapolated backwards; the earliest PC1 is 1996).
- Breakpoints before 1996 among the EKC with PC1 (SAU): 36 of 53 (PC1 extrapolated backwards; the earliest PC1 is 1996).

## 11. PCA of the WGI [V]

- Variance explained by PC1: 86.6% (cumulative PC1-PC2: 92.9%). PC1 loadings: wgi_cc 0.422; wgi_ge 0.422; wgi_pv 0.363; wgi_rl 0.430; wgi_rq 0.418; wgi_va 0.390.

## 12. Autocorrelation [V]

- FAOmar: median AR(1) rho 0.92; Davies p<0.05 in 109 of 144 models; EKC_ci 47; EKC_AR 8 (GN 6/37, GS 2/107; Fisher p 0.004); survive AR among the EKC_ci: 8; BH on Davies: 46; BH on p-AR: 3.
- SAU: median AR(1) rho 0.92; Davies p<0.05 in 102 of 145 models; EKC_ci 53; EKC_AR 8 (GN 4/37, GS 4/108; Fisher p 0.203); survive AR among the EKC_ci: 8; BH on Davies: 52; BH on p-AR: 3.

## 13. Agreement FAOmar - SAU [V]

- Common countries OK 144; same EKC_ci flag 122 (both EKC 39; FAOmar only 8; SAU only 14); median bp ratio SAU/FAOmar 1.000 (p10-p90 0.70-1.41); within +-10%: 56%; Spearman bp 0.951; Spearman delta_post 0.71 (countries EKC in both: 0.87).
