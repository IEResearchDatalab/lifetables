# lifetables (frozen, December 2026)

> **This repository is closed.** No new work goes here. VIG work continues in
> [IEResearchDatalab/vig-pipeline](https://github.com/IEResearchDatalab/vig-pipeline) (formerly `vig-vienna-pipeline`),
> and the temperature-mortality paper with Simon lives in
> [IEResearchDatalab/temperature-mortality-le-li](https://github.com/IEResearchDatalab/temperature-mortality-le-li).

## Why it was closed

- `main` stopped in February 2026. Everything after that sat in branches that were never merged (PRs #3-#10), so `main`
  no longer describes what was done.
- Two repos were doing the same job: climate-adjusted mortality multipliers for European cities. `vig-pipeline` does it
  for the VIG reports (temperature, adaptation, air quality) and is the one the reports, slides and dashboard cite.
- The lifespan-inequality work (PR #9) became Simon's paper, in `temperature-mortality-le-li`.
- The part that has no other home is the **actuarial layer**: cohort life tables and expected present values (EPV) of
  annuities, insurance and reserves. It will be ported to `vig-pipeline` (Python, `vigpipe.actuarial`), with tests that
  reproduce the R results kept here.

## Where everything is

Nothing was deleted. Every branch, including ones that only existed on the lab server, is kept as an `archive/*` tag.

| work | where it is kept | where it continues |
|---|---|---|
| Bucharest, Helsinki and Rome working paper (life table by PCLM, multipliers by age, EPV, `main.tex` tables of March 2026) | `main` (original README below); cross-city EPV summary and RCP 8.5 in tag `archive/single_city` | REPORT: [VIG_technical_report](https://github.com/IEResearchDatalab/VIG_technical_report) |
| Modular R library (`R/epv.R`, `R/cohort_lifetable.R`, `R/rr_basis.R`, ...) and `pipeline/` | tags `archive/refactor-restructure`, `archive/refactor-r-modules`, `archive/refactor-pipeline` (PRs #3-#5) | `vig-pipeline` (port) |
| Actuarial methodology with the collaborator, EURO-CORDEX, reserves (`pipeline/vig_collab_methodology.R`, `vig_climate_reserves.R`) | tag `archive/vig-actuarial-collab-reconciliation` (PR #7) | `vig-pipeline` (port); the EPV chart in the May 2026 board deck came from here (`828120e`) |
| RR curves and EPV tables requested for data (`scripts/260623_rr_curve_epv.R`) | tag `archive/rr_curve_epv` (PR #10) | `vig-pipeline` (port) |
| Country-level ERF, multipliers and maps (`pipeline/plot_country_multipliers.R`) | tags `archive/country-level-rr` (PR #6), `archive/climate-actuarial-modular-r`, `archive/stash-country-level-rr` (an uncommitted change) | board-deck maps came from here (`f30bd58`) |
| GDP vs multiplier, NUTS2 and NUTS3 | tags `archive/gdp-vs-multiplier` (PR #8), `archive/nuts2-gdp-rr-analysis` | not continued |
| Lifespan inequality notebooks (Vienna, Madrid) | tags `archive/lifespan-inequality` (PR #9), `archive/lifespan-inequality-v2` | `temperature-mortality-le-li` |
| Standardised pipeline contracts, verification of PDF tables, choropleths, AN decomposition, `R/lifespan_inequality.R` | tag `archive/modular-integration-standardization` (the most complete R tree) | reference for the port |
| Saving the `argvar` parameters as JSON | tag `archive/historical-baseline` | |
| R Shiny dashboard (`dashboard/`, shinyapps.io) | `main` | [climate-change-effect-backend](https://github.com/IEResearchDatalab/climate-change-effect-backend) and [-frontend](https://github.com/IEResearchDatalab/climate-change-effect-frontend) |

To open an archived branch: `git fetch --tags && git switch -c <name> archive/<name>`.

### Outputs not in git

Results were never committed. They stay on the lab server (vangelis) in `/home/SHARED/lifetables/`: `plots/` (128 files:
maps, heatmaps, EPV charts), `results_csv/` and `results_csv.zip`, `temp_results/`, `notebook/results/` (Vienna and
Madrid life tables), `data/` (4.2 GB of inputs) and `cordex_data/` (52 GB, EURO-CORDEX). Do not delete them: the board
deck and the March report point to files there (see VIG-slides `PROVENANCE.md`).

---

# Original README (February 2026)

## Climate-Adjusted Life Tables for European Cities

This project incorporates temperature-dependent mortality into projected life tables at the city level, following the methodology described in the accompanying working paper (`main.tex`).

## Quick Start (Reproduce Outputs for Bucharest)

From the project root, run each script in order:

```bash
Rscript bucharest_lifetable_pclm.R          # Table 1 — PCLM life table
Rscript plot_rr_curves.R                    # Figure 1 — RR curves by age group
Rscript plot_rr_poster.R                    # Figure 2 — interpolated RR surface
Rscript plot_bucharest_temp_dist_rr.R       # Figure 3 — temp distribution + RR overlay
Rscript plot_bucharest_temp_evolution.R     # Figure 4 — projected temp evolution
Rscript compute_mortality_multiplier_by_age.R  # Figure 5 — mortality multiplier
Rscript compute_cohort_lifetable_financial.R   # Table 5 — financial impact (EPV)
```

All outputs land in `img/` (figures) and `results_csv/` (tables). The LaTeX table is written to `<city>_lifetable_2023.tex` in the project root.

### Description of Outputs

We provide the pipeline [`run_cities.R`](./run_cities.R), that will run the full analysis for three target cities: Bucharest, Helsinki and Rome. The outputs of this pipeline are stored in the `results_csv/` folder, and include:

- [`compute_seasonal_weights.R`](./compute_seasonal_weights.R) computes seasonal mortality weights by age and week of year, using Eurostat weekly death counts and PCLM ungrouping. It produces two CSV files:
  - `seasonal_weights_weekly` contains columns "age", "week", "deaths_pclm", "weight". Weights are normalized so that for each age, the sum of weights across all weeks of the year equals 1.
  - `seasonal_weights_daily` contains columns "age", "doy" (day of year), "week", "weight". Weights are normalized so that for each age, the sum of weights across all days of the year equals 1.

- [`compute_mortality_multiplier_by_age.R`](./compute_mortality_multiplier_by_age.R)
  - `mortality_multiplier_by_age` contains columns "component" (Heat, Cold or Total), "year", "age", "avg_rr" (climate-adjusted RR), "multiplier" (proportion between climate-adjusted RR and baseline RR), "year_label" (numeric).

- [`compute_cohort_lifetable_financial.R`](./compute_cohort_lifetable_financial.R)
  - `cohort_lifetable_climate` contains columns "age", "year", "rcp", "adaptation" (in percentage), "qx_base" (baseline death probability), "qx_clim" (climate-adjusted death probability), "mx_base" (baseline mortality rate), "mx_clim" (climate-adjusted mortality rate), "multiplier" (proportion between climate-adjusted RR and baseline RR), "lx_base" (number of survivors), "lx_clim", "dx_base" (number of deaths), "dx_clim".
  - `financial_impact_summary` contains columns "rcp", "adaptation", "annuity_base", "annuity_clim", "delta_annuity", "pct_delta_annuity", "insurance_base", "insurance_clim", "delta_insurance", "pct_delta_insurance", "reserve_annuity_base", "reserve_annuity_clim", "delta_reserve_annuity", "pct_delta_reserve_annuity", "reserve_ins_base", "reserve_ins_clim", "delta_reserve_ins", "pct_delta_reserve_ins", "reserve_total_base", "reserve_total_clim", "delta_reserve_total", "pct_delta_reserve_total". This table summarises the financial impact of climate change on life insurance and annuity products, expressed in terms of changes in expected present value (EPV) under the baseline and climate-adjusted scenarios.
  - `temp_distribution_baseline` contains columns "temp_bin" (integer), "n_days", "proportion". This represents the distribution of daily mean temperatures in the baseline period (1990-2019) for the city, binned into 1°C intervals.
  - `validation_summary` contains columns "metric", "value".
  - `mortality_multipliers_cohort` contains colums "year", "age", "ssp" (taken directly from rcp), "adaptation", "rcp", "avg_rr", "multiplier".  

---

## Generating for a Different City

All city-specific parameters are centralised in **`config.R`**. To switch cities, follow the steps below.

### Step 1 — Edit `config.R`

Change the three identifiers at the top of the file:

```r
city_code  <- "ES001C"       # URAU code (Urban Audit)
city_name  <- "Madrid"       # Human-readable name (used in titles, file names)
nuts3_code <- "ES300"        # NUTS 3 code (Eurostat projections)
```

All output paths are derived automatically from `city_name`.

#### Finding the right codes

| Code | Where to look |
| :--- | :--- |
| **URAU code** | Must appear in `data/coefs.csv` (854 cities available). List them with: `Rscript -e "d <- data.table::fread('data/coefs.csv'); print(unique(d[['URAU_CODE']]))"` |
| **NUTS 3 code** | [Eurostat NUTS classification](https://ec.europa.eu/eurostat/web/nuts/background). Match the city's NUTS 3 region. |
| **City name** | Any human-readable label — used for plot titles, file names, and filtering Eurostat data. Must match the region label in the Eurostat EUROPOP2019 xlsx files (column `geo`). |

### Step 2 — Prepare City-Specific Data

Three data inputs are city-specific and must be provided or adapted before running the pipeline:

#### 2a. ERA5 2023 Daily Temperature

Edit `data/2023_temp/download_era5_2023.py` and change the bounding box to cover the new city:

```python
"area": [lat_north, lon_west, lat_south, lon_east]  # e.g. [40.6, -3.9, 40.2, -3.5] for Madrid
```

Also update the output filename prefix to match `city_name` (lowercase):

```python
output_file = f"madrid_2023_{month}.nc"
```

Then run the download (requires a CDS API key — see [CDS registration](https://cds.climate.copernicus.eu/)):

```bash
python data/2023_temp/download_era5_2023.py
```

#### 2b. Eurostat EUROPOP2019 Mortality Projections

The script `data/extract_eurostat_projections.R` reads the Eurostat xlsx files and filters by city name. Ensure these files exist in `data/`:

- `proj_19raasmr3__custom_*.xlsx` — probability of dying (qx) by age, sex, NUTS 3
- `proj_19rp3__custom_*.xlsx` — population by age, sex, NUTS 3

Download them from [Eurostat](https://ec.europa.eu/eurostat/databrowser/view/proj_19raasmr3/default/table) for the target NUTS 3 region. Then run:

```bash
Rscript data/extract_eurostat_projections.R
```

This produces `data/<city>_mortality_projections.csv`.

#### 2c. Baseline Life Table Data (Table 1)

`bucharest_lifetable_pclm.R` currently uses Romanian National Institute of Statistics data (`data/POP106A.csv`, `data/POP206K.csv`). For a different country, you need to supply equivalent 5-year grouped population and death counts and update the data loading section at the top of the script to match the new source format.

### Step 3 — Run the Pipeline

Once the data is in place, run the same scripts as in the Quick Start section. All output file names automatically incorporate the city name from `config.R`.

### Step 4 — Update `main.tex` References

The LaTeX file `main.tex` references output files by name. After switching cities, update the `\input{}` and `\includegraphics{}` paths. The key references are:

| LaTeX command | File produced |
| :--- | :--- |
| `\input{<city>_lifetable_2023.tex}` | Life table (Table 1) |
| `\includegraphics{img/<City>_RR_curves.pdf}` | Figure 1 |
| `\includegraphics{img/rr_poster_comparison_ie.png}` | Figure 2 |
| `\includegraphics{img/<city>_temp_dist_rr.pdf}` | Figure 3 |
| `\includegraphics{img/<city>_temp_evolution.pdf}` | Figure 4 |
| `\includegraphics{img/sample_multi.jpg}` | Figure 5 |

---

## Project Structure

### Configuration
| File | Description |
| :--- | :--- |
| `config.R` | **Central city configuration** — change the target city here |

### Data Generation Pipeline (Masselot et al.)

These numbered scripts generate the underlying epidemiological and climate data. They originate from the replication code for [Masselot et al. (2025)](https://doi.org/10.1038/s41591-024-03452-2) and are kept for reference. Data can also be obtained from the [Zenodo repository](https://doi.org/10.5281/zenodo.14004322).

| Script | Description |
| :--- | :--- |
| `01_pkg_params.R` | Load R libraries and define analysis parameters |
| `02_prep_data.R` | Load and prepare city, demographic, and warming-level data |
| `03_attribution.R` | Main health-impact projection loop across cities and scenarios |
| `04_city_le_comparison.R` | Summarise life-expectancy trends |
| `04_tables.R` | Produce tables from the original article |
| `05_plots.R` | Main-text figures from the original article |
| `05_romania_city_lifetables.R` | Romanian city-level life tables |
| `06_plot_claims.R` | Insurance-risk dashboard plots |
| `06_plot_supp.R` | Extended Data figures |
| `06_vis_lifetables.R` | Life-table visualisations |
| `07_plot_scenarios.R` | Scenario comparison dashboards |
| `08_map_romania.R` | Romania map visualisations |

### Working-Paper Pipeline (main.tex)

These scripts produce the figures, tables, and captions referenced in `main.tex`. Each sources `config.R` for the target city.

| Script | Output for main.tex |
| :--- | :--- |
| `bucharest_lifetable_pclm.R` | Table 1 — baseline life table (`<city>_lifetable_2023.tex`) |
| `plot_rr_curves.R` | Figure 1 — RR curves by age group |
| `plot_rr_poster.R` | Figure 2 — interpolated RR surface |
| `plot_bucharest_temp_dist_rr.R` | Figure 3 — temperature distribution + RR overlay |
| `plot_bucharest_temp_evolution.R` | Figure 4 — projected temperature evolution |
| `compute_mortality_multiplier_by_age.R` | Figure 5 — age-specific mortality multiplier |
| `compute_cohort_lifetable_financial.R` | Table 5 — financial impact (EPV changes) |

### Supporting Files

| File/Folder | Description |
| :--- | :--- |
| `functions/` | Shared R functions (`impact.R`, `isimip3.R`, `lifetable.R`) |
| `data/extract_eurostat_projections.R` | Extract Eurostat EUROPOP2019 projections |
| `data/2023_temp/download_era5_2023.py` | ERA5 daily mean temperature download script |
| `data/coefs.csv` | RR coefficients for 854 European cities (from Masselot et al.) |
| `data/tmeanproj.gz.parquet` | Projected daily temperatures by city, SSP, and GCM |
| `data/` | Input data (downloaded from Zenodo; gitignored) |
| `results_csv/` | Output CSV tables (gitignored) |
| `img/` | Figures for LaTeX (gitignored) |
| `fonts/` | Montserrat font files for IE-styled plots |

---

## Prerequisites

### R packages

```r
install.packages(c(
  "terra", "data.table", "arrow", "dplyr", "tidyr", "readr",
  "dlnm", "splines", "ggplot2", "viridis", "patchwork",
  "png", "grid", "showtext", "sysfonts", "showtextdb",
  "ungroup", "readxl"
))
```

### Python (for ERA5 downloads only)

```bash
pip install cdsapi
```

A valid CDS API key is required — see [CDS registration](https://cds.climate.copernicus.eu/).

### Data

The input data necessary to run the analysis are stored on a dedicated [Zenodo repository](https://doi.org/10.5281/zenodo.14004322). Download the `data.zip` archive and extract the files into a `data` folder in the project directory. This can be performed directly from R (see `01_pkg_params.R`).
