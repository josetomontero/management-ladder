# Terms of the data in this repository

The code (`scripts/`) is under the MIT licence (see `LICENSE`).

The tables and figures under `results/` and `figures/` were produced by the authors. As far as the authors' own
contribution goes, they are offered under the Creative Commons Attribution 4.0 International licence (CC BY 4.0), with one
exception: every file that contains values of the Sea Around Us reconstructions is offered under the Creative Commons
Attribution-NonCommercial 4.0 International licence (CC BY-NC 4.0), which is the licence of that source. This applies to
`data_SAU_EEZ/`, to `results/inputs/SAU_fleet_by_EEZ.csv`, `externalization_SAU.csv` and the panels of the series
`SAU`, `SAUeez` and `SAUeezDom`, and to the result tables and figures of those series and of the comparisons among series.

The tables contain values derived from third-party sources. Reuse of those values is subject to the terms of each source,
which take precedence over the licences above. The large raw files of FAO and of the Sea Around Us series by fleet are not distributed here, and
`data_raw/README.md` says where to obtain them. Two files compiled by the authors from those sources and from the
income and governance series (`master_all_data.txt` and an R session file) are not distributed either, so scripts 01, 13
and 14 cannot be run from this repository alone. The inputs that those scripts build are in `results/inputs/`, and the
analyses run from script 02 onwards without the raw files.

## Terms of each source, as consulted on 8 December 2026

| Source | Terms found | Where |
|---|---|---|
| FAO FishStat (capture production, trade) | CC BY 4.0. Datasets may be copied, adapted and redistributed. They may not be used to promote a commercial enterprise. | https://www.fao.org/contact-us/terms/db-terms-of-use/en/ |
| Sea Around Us (catch by fishing entity and by EEZ) | CC BY-NC 4.0, copyright of The University of British Columbia and The University of Western Australia. Use for research, academic publication and other noncommercial purposes, with the citation set in its citation policy. | https://www.seaaroundus.org/terms-and-conditions/ and https://www.seaaroundus.org/citation-policy/ |
| Penn World Table 10.01 | CC BY 4.0. | https://www.rug.nl/ggdc/productivity/pwt/pwt-releases/pwt1001 |
| World Bank (World Development Indicators, Worldwide Governance Indicators) | CC BY 4.0 is the default licence of World Bank datasets. The page of each dataset was not read. | https://datacatalog.worldbank.org/public-licenses |
| Flanders Marine Institute, Marine Regions (EEZ boundaries) | CC BY. The institute asks users not to offer its products for download elsewhere and to inform it of publications that use them. | https://marineregions.org/disclaimer.php |
| UNCTAD classification of economies | Not confirmed: the page of terms did not return its text. | https://unctad.org/terms-and-conditions |
| Fisheries Management Index (Melnychuk et al., 2017, Table S2) | Not confirmed. The table of 28 countries in `data_external/` was transcribed from the supporting information of the article, which is cited in its README. | https://doi.org/10.1073/pnas.1609915114 |

The Sea Around Us site did not respond on the date of the consultation. Its terms were read in the copies kept by the
Internet Archive on 15 October 2026 (terms and conditions) and 31 October 2026 (citation policy).

## Third-party material included

- `data_SAU_EEZ/raw/`: 846 files downloaded from the public interface of the Sea Around Us on 24 November 2026, with the
  catch within each EEZ by fishing country, catch type and reporting status. Licence CC BY-NC 4.0. Cite Pauly, Zeller and
  Palomares (2020) and, for the values of one country or EEZ, its catch reconstruction, as the citation policy asks.
- `data_raw/WGI_long.txt`: Worldwide Governance Indicators (World Bank).
- `data_raw/UNCTAD_GN_GS.txt`, `GlobaSouth_G77.txt` and `global_north_south_worldbank_FY25.txt`: country groups of
  UNCTAD, the Group of 77 and the World Bank.
- `data_external/FMI_Melnychuk_2017_TableS2.csv`: Fisheries Management Index.
- No boundary file of Marine Regions is distributed. The repository contains only the EEZ area of each country derived
  from those boundaries.
