# Raw data

Small raw files included here:

- `UNCTAD_GN_GS.txt`, `GlobaSouth_G77.txt`, `global_north_south_worldbank_FY25.txt`: country groups.
- `WGI_long.txt`: Worldwide Governance Indicators, six dimensions, 1996 onwards (World Bank).

Large raw files, not distributed with the repository. Place them in this folder (or set the environment variable
`ML_RAW` to the folder that holds them) before running scripts 01, 13 and 14:

| File | Content | Source |
|---|---|---|
| `Capture_2025/Capture_Quantity.csv`, `Capture_2025/CL_FI_COUNTRY_GROUPS.csv` | FAO global capture production | FAO FishStat, release 2025.1.0 |
| `Global_Trade_Aggregated_Quantity_English.csv` | FAO trade in fishery products, quantities | FAO FishStat |
| `SAU_GLOBAL_1_ v50_1/sau_global_catch_EEZ.csv` | Sea Around Us catch by fishing entity | seaaroundus.org |
| `master_all_data.txt` | Country-year master table: GDP per capita (Penn World Table 10.01 and World Bank), governance indicators and their first principal component, EEZ area, population | compiled by the authors |
| `R_session_Breaks_GS_GN_analisys_v2.RData` | R session with the master table that holds the Sea Around Us catches by fleet | compiled by the authors |

The derived inputs built from these files are in `results/inputs/`, so the analyses from script 02 onwards run
without the raw files.
