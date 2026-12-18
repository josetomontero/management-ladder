# Decoupling of fishing intensity from economic growth

Code and data for the manuscript "Decoupling of Fishing Intensity from Economic Growth across 144 Countries"
(Montero et al., submitted to *Fish and Fisheries*).

For each country, the analysis fits a segmented regression of log10 fishing intensity (marine catch per km² of Exclusive
Economic Zone, 1950–2019) on log10 GDP per capita (PPP), and compares the Global North and the Global South for four
catch series.

## Contents

| Folder | Content |
|---|---|
| `scripts/` | R and Python scripts, numbered in the order in which they run |
| `data_raw/`, `data_external/`, `data_SAU_EEZ/` | Input data (each folder has a README; the large raw files are not distributed) |
| `results/inputs/` | Country-year panels used by all analyses, one per catch series |
| `results/` | Results by catch series (`country_results.csv`, one row per country) and tables of the manuscript (`tables/`) |
| `figures/` | Figures of the manuscript (`manuscript_6fig_FAO/`, where `Fig_3b` is Figure 3) and of the supporting information |

Catch series: `FAOmar` (primary: FAO capture production in marine areas, by national fleet), `SAU` (Sea Around Us, by
national fleet), `SAUeez` (Sea Around Us, catch within the EEZ, all fleets), `SAUeezDom` (within the EEZ, own fleet).
`FAO` (all areas) and `FAOterr` (overseas territories assigned to the sovereign state) are sensitivity analyses.

## How to reproduce

Run from the repository root. The first three steps need the raw data listed in `data_raw/README.md`. All other steps
run from the panels in `results/inputs/`.

```
# 1. Country-year panels (need the raw data)
Rscript scripts/01_build_inputs.R
Rscript scripts/13_build_SAUeez.R
Rscript scripts/14_trade_externalization.R   # run again after step 2

# 2. Models by country (several minutes per series; seed 20260301)
for S in FAOmar SAU SAUeez SAUeezDom FAO FAOterr; do Rscript scripts/02_master_reanalysis.R $S 2000; done

# 3. Governance, sensitivity analyses and tables
Rscript scripts/20_governance_income.R
Rscript scripts/23_audit_sensitivities.R
Rscript scripts/24_review_sensitivities.R
Rscript scripts/03_compare_series.R
Rscript scripts/04_manuscript_tables.R
Rscript scripts/06_tables.R
Rscript scripts/07_text_numbers.R
Rscript scripts/09_comparison_FAO_SAU.R
Rscript scripts/27_management_index.R
Rscript scripts/26_adjusted_test_power.R     # about 8 minutes with 8 cores
Rscript scripts/25_peer_review.R

# 4. Figures and supporting information
for S in FAOmar SAU SAUeez SAUeezDom; do bash scripts/run_08_all.sh $S; done
Rscript scripts/11_new_figures_original_theme.R
for S in FAOmar SAU SAUeez; do SRC=$S Rscript scripts/12_fig_combined.R; Rscript scripts/17_fig3b.R $S; done
Rscript scripts/15_fig_series_comparison.R                       # Figure 7
SRC=FAOmar Rscript scripts/22_fig6_standardized_trajectories.R   # Figure 6
python3 scripts/21_fig1_conceptual_framework.py                  # Figure 1
SRC=FAOmar Rscript scripts/18_fig_supp_noEKC_pages.R
python3 scripts/19_build_supplement.py Supplement_build          # supporting information and Table S1
```

## Software

R 4.5.1 with `segmented` 2.1-4, `dplyr`, `tidyr`, `data.table`, `sandwich`, `lmtest`, `ggplot2`, `patchwork`, `scales`,
`sf`, `rnaturalearth`, `countrycode`, `ragg`, `openxlsx`. Python 3 with `matplotlib`, `python-docx`, `openpyxl`,
`Pillow`. Figure text uses Helvetica Light (macOS font).

## Data sources

- FAO. Global capture production and trade statistics (FishStat, release 2025.1.0). Licence CC BY 4.0.
- Sea Around Us. Catch reconstructions by fishing entity and by EEZ (Pauly, Zeller & Palomares, 2020), seaaroundus.org. Licence CC BY-NC 4.0.
- Penn World Table 10.01 (Feenstra, Inklaar & Timmer, 2015; https://doi.org/10.34894/QT5BCC). For 14 countries that are
  not in the Penn World Table, income is the World Bank GDP per capita at PPP (listed in `results/inputs/income_source_by_country.csv`).
- Worldwide Governance Indicators (Kaufmann, Kraay & Mastruzzi, 2010).
- Fisheries Management Index (Melnychuk, Peterson, Elliott & Hilborn, 2017, Table S2; https://doi.org/10.1073/pnas.1609915114).
- Flanders Marine Institute (2024). Intersect of the Exclusive Economic Zones and IHO sea areas, version 5.
- UNCTAD classification of economies; G77 membership; World Bank income classification.

## Licence and citation

Code under the MIT licence (`LICENSE`). Derived tables and figures under CC BY 4.0, and under CC BY-NC 4.0 when they
contain values of the Sea Around Us, subject to the terms of the data sources (`DATA_TERMS.md`). How to cite: `CITATION.cff`.
