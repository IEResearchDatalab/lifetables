#!/usr/bin/env Rscript
################################################################################
#
# Extract Minimal Data for Bucharest Climate Mortality Analysis
#
# This script extracts and prepares a minimal dataset for reproducing the
# final EPV tables shown in main.tex, focusing only on Bucharest.
#
# Outputs (all written to notebook_data/):
#   1. baseline_mortality.csv - Baseline mortality projections by age/year
#   2. rr_coefficients.csv - Relative risk spline coefficients by age group
#   3. temp_2023_baseline.csv - 2023 daily temperature distribution
#   4. temp_projections.csv - Future temperature distributions by year and scenario
#   5. mortality_multipliers.csv - Pre-computed climate multipliers (if available)
#
################################################################################

library(data.table)
library(arrow)
library(dplyr)
library(terra)

# Helper functions for string operations
`%+%` <- function(a, b) paste0(a, b)
Rep <- function(x, n) paste(rep(x, n), collapse = "")

# Load configuration
source("config.R")

# Create output directory
output_dir <- "notebook_data"
if (!dir.exists(output_dir)) dir.create(output_dir, recursive = TRUE)

cat("Extracting minimal data for Bucharest climate mortality analysis...\n\n")

#------------------------------------------------------------------------------
# 1. Extract Baseline Mortality Projections
#------------------------------------------------------------------------------

cat("1. Extracting baseline mortality projections...\n")

mort_proj <- fread(sprintf("data/%s_mortality_projections.csv", city_name_lower))

# Keep essential columns only
mort_export <- mort_proj[, .(
  year = year,
  age = age,
  qx = qx,        # Death probability
  mx = mx,        # Central death rate
  ax = ax,        # Fraction of year lived
  pop_total = pop_total
)]

fwrite(mort_export, file.path(output_dir, "baseline_mortality.csv"))
cat(sprintf("   Saved %d rows (ages %d-%d, years %d-%d)\n", 
            nrow(mort_export), 
            min(mort_export$age), max(mort_export$age),
            min(mort_export$year), max(mort_export$year)))

#------------------------------------------------------------------------------
# 2. Extract RR Coefficients for Bucharest
#------------------------------------------------------------------------------

cat("\n2. Extracting RR coefficients...\n")

coefs_all <- fread("data/coefs.csv")
coefs_buch <- coefs_all[URAU_CODE == city_code, .(
  agegroup = agegroup,
  b1 = b1,
  b2 = b2,
  b3 = b3,
  b4 = b4,
  b5 = b5
)]

fwrite(coefs_buch, file.path(output_dir, "rr_coefficients.csv"))
cat(sprintf("   Saved coefficients for %d age groups\n", nrow(coefs_buch)))

#------------------------------------------------------------------------------
# 3. Extract 2023 Temperature Baseline
#------------------------------------------------------------------------------

cat("\n3. Extracting 2023 temperature baseline...\n")

nc_files <- list.files("data/2023_temp", 
                      pattern = paste0(city_name_lower, "_2023_\\d{2}\\.nc$"),
                      full.names = TRUE)
nc_files <- sort(nc_files)

if (length(nc_files) == 0) {
  cat("   WARNING: No 2023 temperature files found!\n")
  temp_2023 <- data.table(date = as.Date(character(0)), tmean = numeric(0))
} else {
  temp_2023_list <- lapply(nc_files, function(f) {
    r <- rast(f)
    vals <- global(r, "mean", na.rm = TRUE)$mean
    vals_celsius <- vals - 273.15
    month <- as.numeric(gsub(".*_(\\d{2})\\.nc$", "\\1", f))
    n_days <- nlyr(r)
    start_date <- as.Date(paste0("2023-", sprintf("%02d", month), "-01"))
    dates <- seq(start_date, by = "day", length.out = n_days)
    data.table(date = dates, tmean = vals_celsius)
  })
  temp_2023 <- rbindlist(temp_2023_list)
  temp_2023 <- temp_2023[order(date)]
}

fwrite(temp_2023, file.path(output_dir, "temp_2023_baseline.csv"))
cat(sprintf("   Saved %d daily temperature values\n", nrow(temp_2023)))
if (nrow(temp_2023) > 0) {
  cat(sprintf("   Mean: %.2f°C, Range: [%.2f, %.2f]°C\n", 
              mean(temp_2023$tmean), min(temp_2023$tmean), max(temp_2023$tmean)))
}

#------------------------------------------------------------------------------
# 4. Extract Temperature Projections (Summarized)
#------------------------------------------------------------------------------

cat("\n4. Extracting temperature projections...\n")

# Load projected data
proj_data <- open_dataset("data/tmeanproj.gz.parquet") %>%
  filter(URAU_CODE == city_code) %>%
  collect() %>%
  as.data.table()

proj_data[, year := as.integer(format(date, "%Y"))]

# Get GCM columns (exclude problematic models)
if (!exists("gcmexcl")) gcmexcl <- c("CMCC_CM2_SR5", "TaiESM1")
gcm_cols <- names(proj_data)[grepl("^tas_", names(proj_data))]
gcm_cols <- gcm_cols[!gsub("tas_", "", gcm_cols) %in% gcmexcl]

cat(sprintf("   Using %d GCMs\n", length(gcm_cols)))

# For each year and SSP, save daily temperatures to capture full variation
# Include every 5 years to balance file size and scenario differentiation
temp_proj_export <- data.table()

for (ssp_val in c("hist", "1", "2", "3")) {
  ssp_label <- c("hist"="Historical", "1"="RCP 2.6", "2"="RCP 4.5", "3"="RCP 7.0")[ssp_val]
  ssp_data <- proj_data[ssp == ssp_val]
  
  # Get all available years and select every 5th year (plus key years)
  all_years_avail <- sort(unique(ssp_data$year))
  key_years <- c(2023, 2025, seq(2030, 2099, by = 5))
  years_to_use <- sort(unique(c(key_years[key_years %in% all_years_avail])))
  
  for (yr in years_to_use) {
    year_data <- ssp_data[year == yr]
    
    if (nrow(year_data) == 0) next
    
    # Average across all GCMs for each day
    temps_daily <- year_data[, .(
      date = date,
      temp_mean = rowMeans(.SD, na.rm = TRUE)
    ), .SDcols = gcm_cols]
    
    temps_daily[, `:=`(
      year = yr,
      ssp = ssp_val,
      scenario = ssp_label
    )]
    
    temp_proj_export <- rbind(temp_proj_export, temps_daily)
  }
}

# Sort and export
temp_proj_export <- temp_proj_export[order(ssp, year, date)]
fwrite(temp_proj_export, file.path(output_dir, "temp_projections.csv"))
cat(sprintf("   Saved %d daily temperature records across %d years and %d scenarios\n",
            nrow(temp_proj_export), 
            length(years_to_use),
            length(unique(temp_proj_export$scenario))))

#------------------------------------------------------------------------------
# 5. Copy Pre-computed Mortality Multipliers (if available)
#------------------------------------------------------------------------------

cat("\n5. Checking for pre-computed mortality multipliers...\n")

mult_file <- sprintf("results_csv/%s_mortality_multipliers_cohort.csv", city_name_lower)
if (file.exists(mult_file)) {
  multipliers <- fread(mult_file)
  fwrite(multipliers, file.path(output_dir, "mortality_multipliers.csv"))
  cat(sprintf("   Saved %d mortality multiplier records\n", nrow(multipliers)))
  cat(sprintf("   Years: %d-%d, Ages: %d-%d\n",
              min(multipliers$year), max(multipliers$year),
              min(multipliers$age), max(multipliers$age)))
} else {
  cat("   No pre-computed multipliers found (will need to compute in notebook)\n")
}

#------------------------------------------------------------------------------
# 6. Create Data Dictionary
#------------------------------------------------------------------------------

cat("\n6. Creating data dictionary...\n")

dictionary <- "# Bucharest Climate Mortality Data Dictionary

## Files Overview

This directory contains minimal data for reproducing the climate-adjusted life table 
and EPV calculations shown in main.tex, focused on Bucharest only.

### 1. baseline_mortality.csv
Eurostat EUROPOP2019 mortality projections for Bucharest (NUTS3: RO321).

Columns:
- year: Calendar year (2019-2100)
- age: Age in completed years (0-100)
- qx: Annual probability of death (between ages x and x+1)
- mx: Central death rate
- ax: Average fraction of year lived by those who die
- pop_total: Total population

Source: data/bucharest_mortality_projections.csv (generated by extract_eurostat_projections.R)

### 2. rr_coefficients.csv
Relative risk spline basis coefficients for temperature-mortality relationship.

Columns:
- agegroup: Age group (20-44, 45-64, 65-74, 75-84, 85+)
- b1, b2, b3, b4, b5: Spline basis coefficients for relative risk curve

Source: data/coefs.csv (filtered for URAU_CODE = RO001C)
Reference: Masselot et al. (2025) - Estimating temperature-related mortality

### 3. temp_2023_baseline.csv
Daily mean temperature for Bucharest in 2023 (ERA5 reanalysis).

Columns:
- date: Date (YYYY-MM-DD)
- tmean: Daily mean temperature (°C)

Source: data/2023_temp/bucharest_2023_*.nc (monthly NetCDF files)

### 4. temp_projections.csv
Projected daily mean temperatures for key years under different RCP scenarios.
Multi-GCM ensemble mean.

Columns:
- date: Date (YYYY-MM-DD)
- temp_mean: Daily mean temperature (°C), averaged across GCMs
- year: Year
- ssp: SSP code (hist, 1, 2, 3)
- scenario: Scenario label (Historical, RCP 2.6, RCP 4.5, RCP 7.0)

Key years included: 2023, 2030, 2040, 2050, 2060, 2070, 2080, 2090, 2099

Source: data/tmeanproj.gz.parquet (filtered for URAU_CODE = RO001C)

### 5. mortality_multipliers.csv (optional)
Pre-computed climate-driven mortality multipliers.

Columns:
- year: Calendar year
- age: Age in completed years
- ssp: SSP code
- adaptation: Adaptation scenario (e.g., \"0%\", \"50%\", \"90%\")
- rcp: RCP label (e.g., \"RCP 2.6\")
- avg_rr: Average relative risk for the year
- multiplier: Mortality multiplier (avg_rr / baseline_rr)

Source: results_csv/bucharest_mortality_multipliers_cohort.csv
(generated by compute_cohort_lifetable_simulation.R)

If this file is not present, multipliers need to be computed from temperature 
projections and RR coefficients.

## Methodology

The climate-adjusted mortality calculation follows these steps:

1. Compute RR curves from coefficients (using dlnm basis functions)
2. Apply RR curves to temperature distributions to get annual mean RR
3. Compute mortality multipliers: multiplier = RR_year / RR_2023
4. Adjust baseline mortality: mx_climate = mx_baseline × multiplier
5. Convert to death probabilities: qx = mx / (1 + (1-ax) × mx)
6. Build cohort life tables and compute EPVs

See main.tex for full mathematical details and references.

## City Parameters

- URAU_CODE: RO001C
- City Name: Bucharest
- NUTS3 Code: RO321
- Country: Romania

## References

- Masselot et al. (2025). Estimating excess mortality from temperature exposure
- Eurostat EUROPOP2019 regional projections
- CMIP6 climate model projections (bias-corrected)
"

writeLines(dictionary, file.path(output_dir, "README.md"))

#------------------------------------------------------------------------------
# Summary
#------------------------------------------------------------------------------

cat("\n" %+% Rep("=", 70) %+% "\n")
cat("EXTRACTION COMPLETE\n")
cat(Rep("=", 70) %+% "\n\n")

cat(sprintf("All data written to: %s/\n\n", output_dir))

cat("Files created:\n")
cat("  1. baseline_mortality.csv - Baseline mortality projections\n")
cat("  2. rr_coefficients.csv - Temperature-mortality RR curves\n")
cat("  3. temp_2023_baseline.csv - 2023 temperature distribution\n")
cat("  4. temp_projections.csv - Future temperature projections\n")
cat("  5. mortality_multipliers.csv - Pre-computed multipliers (if available)\n")
cat("  6. README.md - Data dictionary\n")

cat("\nYou can now use this data to:\n")
cat("  - Reproduce the EPV tables in main.tex\n")
cat("  - Create a simplified notebook demonstration\n")
cat("  - Understand the data requirements for other cities\n")

cat("\nNext step: See the companion notebook for the complete workflow.\n\n")
