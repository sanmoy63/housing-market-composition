# Data Availability Statement

The code in this repository relies on data that **cannot be redistributed here**
because it is restricted, licensed, or too large. This document lists every
source, its access conditions, and where the scripts expect it. No data files
are committed to the repository.

| Data | Used in | Access | Redistribution |
|---|---|---|---|
| **WoON housing survey** (`WoON2024_e_1.0.sav`) | Ch2 structural estimation, floorspace/demographics | Statistics Netherlands (CBS) / WoON, on application to researchers | **Not permitted** — apply directly |
| **NVM transaction data** (`df_nvm25_2026.rds`) | Ch2 hedonics, Ch3 calibration | Licensed via the research institution (Brainbay/NVM) | **Not permitted** — licensed |
| **Commuting origin–destination matrix** (`baselineOD_thin.csv`) | Ch3 gravity inversion & solver | Derived intermediate built from ODiN + CBS commuting data | Regenerable from the sources below; not committed |
| **ODiN 2023 travel survey** (`ODiN2023_Databestand.xlsx`) | Ch3 income calibration (step 3) | CBS / DANS, on request | Per CBS/DANS terms |
| **CBS StatLine population** (e.g. `71486ned`) | Ch3 demographic shares | Open data — [opendata.cbs.nl](https://opendata.cbs.nl) | Open (CBS terms) |
| **OpenStreetMap** (Netherlands extract) | Amenity / school geocoding (upstream of derived `.rds`) | Open — [geofabrik.de](https://download.geofabrik.de) | Open (ODbL, attribution) |

## Important: CBS microdata compliance

WoON and CBS microdata are accessed inside the CBS secure/remote environment.
Microdata **may not be exported**, and any aggregated output (tables, figures)
must pass **CBS output review** before leaving that environment. Only
output-checked aggregates may ever be committed to this repository (in a
dedicated `results/` folder, added explicitly). When in doubt, publish the
*figure*, not the underlying cell values.

## Expected local layout

The scripts read data by relative or home-directory paths. After obtaining the
data, place it so these resolve (or adjust `config.R`):

```
<repo root>/
├── Housingdemographics/NVM25/WoON2024_e_1.0.sav
├── Data/NVM25/df_nvm25_2026.rds
├── Data/ODIN2023/ODiN2023_Databestand.xlsx
├── Data/Population/71486ned_*.csv
├── Data/housing_with_education_facilities.rds
└── baselineOD_thin.csv
```

> **Note:** several scripts still contain absolute paths from the original
> machine (e.g. `/home/sanmoy/...`, `~/Sanmoy_ESE/...`). These are being migrated
> to `config.R`; until then, edit the path at the top of each script or set the
> working directory to the repository root.
