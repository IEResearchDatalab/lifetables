# Enhanced Copilot Prompt: Project Integration Edition

## Critical Implementation Constraints

### 1) File schema compliance
- Multiplier files must include: ssp, adaptation, year, age.
- Exact naming patterns:
  - Projections: mortality_projections_<CITYID>.csv
  - Multipliers: mortality_multipliers_<ENTITY>_<SCENARIO>.csv

### 2) Configuration handling
- Source city codes only from config_city_codes.json.

### 3) New feature requirements
- Support CLI parameters:
  - --city (single city)
  - --cities=<comma-separated list>
- Geospatial adapter output must be:
  - results_csv/geospatial_lifetable_adapter.csv

## Pipeline Integration Points

```mermaid
graph LR
  A[Multiplier Calculation] -->|Enhanced Schema| B[Life Tables]
  B -->|CLI Targeting| C[Single-City Runs]
  B -->|Adapter| D[Geospatial Maps]
  C --> E[Financial Reports]
```

## Code Generation Rules
- Validate all inputs against schema before processing.
- Maintain backward compatibility with batch processing.
- Include smoke tests for pipeline integration.
- Use IE SciTech palette for visualizations:
  - #2A5C8A
  - #4DAF4A
  - #E41A1C

## Visualization requirements

### 1) Geospatial mortality risk choropleths
- Script: pipeline/plot_choropleth_mortality_risk.R
- Input: results_csv/geospatial_lifetable_adapter.csv
         results_csv/mortality_multiplier_by_age_country.csv
         data/CNTR_RG_20M_2020_4326.geojson
- Outputs: plots/choropleth_ssp3_triplot.{pdf,png}
           plots/choropleth_rcp_comparison_2075.{pdf,png}
- Use geom_sf country fill (multiplier) + geom_sf city bubbles (excess deaths).

### 2) AN decomposition plots
- Script: pipeline/plot_an_decomposition.R
- Input: results_csv/cohort_lifetable_climate_<city>.csv
         results_csv/mortality_multipliers_<CITYID>_cohort_all.csv
- Outputs: plots/an_decomp_stacked_age_category.{pdf,png}
           plots/an_heat_cold_trend_cities.{pdf,png}
           plots/an_age_gradient_heatmap.{pdf,png}
- Temperature categories: Extreme cold, Moderate cold, Moderate heat, Extreme heat.
- Age group disaggregation: 20-44, 45-64, 65-74, 75-84, 85+.

### 3) Multiplier comparison heatmaps
- Script: pipeline/plot_multiplier_heatmaps.R
- Input: results_csv/mortality_multipliers_<CITYID>_cohort_all.csv
         results_csv/multiplier_ts_country.csv
- Outputs: plots/multiplier_heatmap_age_year_ssp.{pdf,png}
           plots/multiplier_ssp_comparison_cities.{pdf,png}
           plots/multiplier_temporal_ribbon_adaptation.{pdf,png}
           plots/multiplier_country_gcm_ribbons.{pdf,png}

## Visualization palette
- #2A5C8A  cool blue / RCP 2.6 / cold risk
- #4DAF4A  green / safe / low risk
- #E41A1C  red / alert / extreme heat / RCP 7.0
- #F0A500  amber / moderate / RCP 4.5

## Operational commands
- Full default run:
  - Rscript pipeline/run_cities.R
- Single city run:
  - Rscript pipeline/run_cities.R --city Bucharest
- Multi city run:
  - Rscript pipeline/run_cities.R --cities=Bucharest,Helsinki
- Config drift monitor:
  - Rscript pipeline/monitor_config_drift.R
- Multiplier schema validation:
  - Rscript pipeline/validate_multiplier_schema.R
- Integration smoke test:
  - Rscript pipeline/smoke_test_integration.R
- Geospatial adapter build:
  - Rscript pipeline/adapt_lifetable_to_geospatial.R
- Choropleth maps:
  - Rscript pipeline/plot_choropleth_mortality_risk.R
- AN decomposition:
  - Rscript pipeline/plot_an_decomposition.R
- Multiplier heatmaps:
  - Rscript pipeline/plot_multiplier_heatmaps.R
