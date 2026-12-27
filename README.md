# Housing Market Composition — Replication Code

Model estimation and simulation code for two chapters of the PhD thesis
*Essays in Spatial and Urban Economics* (Sanmoy Mukherjee, University of Genoa,
38th cycle):

- **Chapter 2 — *Preferences for Segmented Housing Markets***
- **Chapter 3 — *The Composition of Housing Market in Urban Development***

This repository contains **only the scripts that estimate the structural
parameters and solve/simulate the spatial general-equilibrium model.** Data
preparation, geospatial cleaning, exploratory, and plotting-only scripts are
deliberately excluded.

> **The datasets are not distributed here.** The two core sources (the Dutch
> WoON housing survey and NVM transaction data) are restricted/licensed. See
> [`DATA_AVAILABILITY.md`](DATA_AVAILABILITY.md) for every source and how to
> obtain it.

> **Current value of ρ.** The current version of the paper (December 2026) uses
> an elasticity of substitution between house types of **ρ ≈ 3.2**, estimated
> with four household groups. The code here is the earlier thesis version with
> three groups, where the estimate was ρ = 1.11, so it does not reproduce the
> current results.

## Repository layout

```
R_Code/        model estimation + spatial GE solver + counterfactuals
ESE_paper/     household-shock counterfactual
setup.R        one-time package installation + data-path configuration
```

Internal `source()` calls assume the working directory is the repository root
and that model scripts live under `R_Code/` — the original layout is preserved
for exactly that reason.

## Chapter 2 — Preferences for Segmented Housing Markets

Documents demographic segmentation of the housing market and structurally
estimates the elasticity of substitution across housing types.

| Script | Produces in the thesis |
|---|---|
| `R_Code/_beta_rho.R` | **Table `tab:rho`** — substitutability parameter, thesis estimate ρ = 1.11 (**current paper: ρ ≈ 3.2**, see note above); expenditure-share equation |
| `R_Code/ces_est.R` | CES parameter estimation (feeds `tab:CESparms`) |
| `R_Code/_rho.R`, `_alpha.R`, `_alpha_beta.R`, `_beta_rho_income.R`, `_beta_rho_uniform.R` | Supporting α / β / ρ estimates and income / uniform variants |
| `R_Code/lcl_seg_ols.R`, `lcl_seg_fe.R`, `lc_segm_fe_ols_SM.R` | **Table `tab:segmentownprice`** — segment own-price hedonics (own-segment supply elasticity ≈ −0.14) |

## Chapter 3 — The Composition of Housing Market in Urban Development

A spatial general-equilibrium model with three household types and three housing
categories, calibrated to observed sorting and segment-specific prices, then used
for counterfactuals.

**Core model (run in order via `run_sge.R`):**

| Script | Role |
|---|---|
| `R_Code/run_sge.R` | Master script — runs steps 1–5 |
| `R_Code/sge_step1.R` | Setup & global parameters |
| `R_Code/sge_step2.R` | Data loading & gravity inversion |
| `R_Code/sge_step3.R` | Recover wages, productivity, amenities (fundamentals) |
| `R_Code/sge_step4.R` | Spatial equilibrium solver (fixed-point iteration) |
| `R_Code/sge_step5.R` | Baseline equilibrium + housing-supply shock |
| `R_Code/sge_step1_uniform.R` … `sge_step5_uniform.R` | Uniform-demographics benchmark → **`tab:variationvsuniform`**, `residshare` figures |

**Identifying fundamentals:**

| Script | Produces |
|---|---|
| `R_Code/gravity_by_hhtype.R`, `gravity_table.R` | Gravity equation by household type — **`eq:gravityempirical`** |
| `R_Code/table3_b_ij.R`, `iv_est_bij.R` | Bilateral commuting term `b_ij` (IV estimation) |

**Counterfactuals & scenarios:**

| Script | Produces |
|---|---|
| `R_Code/spt_misallc.R` | **`misallocationGE*` figures** — 20–37pp misallocation |
| `R_Code/replicate_rotterdam_counterfactual.R` | **`ShockRdamhtype*` figures** — Rotterdam supply shock |
| `R_Code/replicate_figure3_3.R` | **`ageinghtype*` figures + `tab:seniorgrowth`** — aging scenario |
| `R_Code/replicate_table4_master.R`, `replicate_table3_4.R` | Tables 3 & 4 |
| `R_Code/unif_demog.R`, `compare_demog_prices.R` | Baseline vs uniform price comparison |
| `ESE_paper/sge_step5_houshck.R` | Household-shock counterfactual |

## Reproducing

1. Obtain the data (see [`DATA_AVAILABILITY.md`](DATA_AVAILABILITY.md)) and place
   it where `config.R` expects.
2. Install dependencies: `source("setup.R")`.
3. Estimate structural parameters (Chapter 2), then run the model:
   ```r
   source("R_Code/run_sge.R")
   ```

Estimated on R 4.6. Key packages: `fixest`, `micEconCES`, `systemfit`,
`minpack.lm`, `dplyr`, `tidyr`, `haven`, `sf`.

## License

Code released under the MIT License (see [`LICENSE`](LICENSE)). The thesis text,
figures, and data are **not** covered by this license and remain © 2026 Sanmoy
Mukherjee, all rights reserved.
