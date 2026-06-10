# Project Evolution Summary

## Implemented

### 1) Configuration Unification
- pipeline/config.R now loads city mappings from config_city_codes.json.
- Added shared filename helper functions:
  - build_multiplier_scenario_tag
  - multiplier_output_file
  - cohort_multiplier_pattern_file
  - projection_output_file

### 2) Cohort Multiplier Schema Expansion
- pipeline/compute_multipliers.R now generates cohort multipliers with dimensions:
  - ssp, adaptation, year, age
- Scenario files are produced in standardized and compatibility naming patterns.
- Consolidated cohort file is also exported per city code.

### 3) Pipeline Integration Updates
- pipeline/compute_lifetables.R now loads standardized scenario multiplier files.
- Added multiplier schema checks before life-table construction.
- Updated projection input to standardized city-id naming.
- pipeline/run_cities.R now copies standardized projection files before life-table step.

### 4) Runner Ergonomics
- pipeline/run_cities.R now supports CLI selection:
  - --city <Name>
  - --city=<Name>
  - --cities=<Name1,Name2>

### 4.1) Projection processing function (schema-first)
- Added process_city_mortality_projections() in R/load_data.R.
- The function validates required projection schema (year, age, qx, mx),
  fills ax if missing, enforces unique (year, age), and writes standardized
  output to results_csv/mortality_projections_<CITYID>.csv.
- pipeline/run_cities.R now uses this function in Step 3.5.

### 5) Verification Tooling
- pipeline/validate_multiplier_schema.R
  - Validates required columns, uniqueness, and multiplier positivity.
- pipeline/smoke_test_integration.R
  - Validates projection/multiplier overlap contract for at least one city.
- pipeline/monitor_config_drift.R
  - Detects hardcoded config drift and enforces JSON-backed config.

### 6) Geospatial Adapter
- pipeline/adapt_lifetable_to_geospatial.R
  - Converts cohort life-table outputs to map-ready city/year/scenario metrics.
  - Outputs results_csv/geospatial_lifetable_adapter.csv.

### 7) Prompt constraints alignment
- Refreshed context/copilot_integration_prompt.md with:
  - strict file schema constraints,
  - config source-of-truth policy,
  - CLI targeting requirements,
  - integration graph,
  - IE SciTech palette guidance (#2A5C8A, #4DAF4A, #E41A1C).

## Verification Status Snapshot
- Config Drift Monitor: pass
- Integration Smoke Test: pending artifact generation
- Multiplier Schema Validation: pending artifact generation

## Immediate Operational Sequence
1. Run one city:
   - Rscript pipeline/run_cities.R --city Bucharest
2. Validate schema:
   - Rscript pipeline/validate_multiplier_schema.R
3. Smoke test:
   - Rscript pipeline/smoke_test_integration.R
4. Produce map-ready adapter output:
   - Rscript pipeline/adapt_lifetable_to_geospatial.R
