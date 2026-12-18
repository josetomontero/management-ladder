# Sea Around Us: catch within EEZs (spatially allocated)

Downloaded 2026-11-24 from the public Sea Around Us API (https://api.seaaroundus.org/api/v1/).
- `eez_list.json`: list of 282 EEZ regions (`/eez/?nospatial=true`).
- `raw/<region_id>_<dim>.json`: annual tonnage 1950-2019 in each EEZ by dimension (`/eez/tonnage/<dim>/?format=json&limit=400&region_id=<id>`):
  `country` (fishing country), `catchtype` (landings, discards), `reporting-status` (reported, unreported).
Catch is total catch (landings + discards); landings are obtained with the EEZ-year landings share from `catchtype`.
Built into panels by `scripts/13_build_SAUeez.R`. Cite: Pauly, Zeller & Palomares (eds), Sea Around Us concepts, design and data (seaaroundus.org).
