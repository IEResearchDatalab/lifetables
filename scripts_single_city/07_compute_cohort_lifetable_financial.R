#!/usr/bin/env Rscript
# compute_cohort_lifetable_financial.R
#
# Purpose:
# - Compute two concise financial tables (EPV summaries) used in the paper
#   without building full cohort life-tables. The outputs are written as CSV
#   files in `tables/`:
#     - `epv_age_year.csv` : EPVs by chosen ages and years (annuity + insurance)
#     - `epv_discount_rate.csv` : EPVs for a fixed age/year across discount rates
#
# Approach (high level):
# 1. Read baseline mortality projections (Eurostat-style) and, if available,
#    climate-driven mortality multipliers precomputed elsewhere.
# 2. For a given initial age $x$ and calendar year $y$ we extract a 1-year
#    step sequence of death probabilities $q_{x+k,y+k}$ for $k=0,1,2,\dots$.
#    - If climate multipliers are provided we convert baseline central rates
#      $m_{x,y}$ to climate-adjusted $m^{(c)}_{x,y} = m_{x,y}\times$multiplier
#      and then to $q$ via the usual approximation below.
#
# Key formulae used (also shown in the paper):
# - Conversion from central death rate $m$ to annual death probability $q$:
#   $$q = \frac{m}{1 + (1 - a) m},$$
#   where $a$ is the average fraction of the year lived in case of death
#   (commonly $a\approx 0.5$ for 1-year age intervals).
#
# - Whole-life annuity-due EPV (unit payments at the beginning of each year):
#   $$\ddot{a}_x = \sum_{k=0}^{\infty} v^{k} \, {}_{k}p_x$$
#   where $v = (1+i)^{-1}$ and ${}_{k}p_x = \prod_{j=0}^{k-1} (1-q_{x+j})$.
#
# - Whole-life (unit) insurance EPV (payment at year of death):
#   $$A_x = \sum_{k=0}^{\infty} v^{k+1} \, {}_{k}p_x \, q_{x+k}.
#
# Notes and implementation choices:
# - We truncate sequences when mortality projections or multipliers are
#   missing for a required year/age pair; this avoids spurious `NA -> 1` fallbacks
#   that would artificially set survival to zero.
# - The code is deliberately compact and uses the same variable names as in
#   other scripts to keep the pipeline traceable.

library(data.table)

# Load configuration (city, labels, EPV table controls, etc.)
source("config.R")

# Helpers
# Convert central death rate to 1-year death probability
# Implements the formula: q = m / (1 + (1-a) m)
mx_to_qx <- function(mx, ax) mx / (1 + (1 - ax) * mx)

#------------------------------------------------------------------------------
# Compute Mortality Multipliers for All Years and Scenarios
#------------------------------------------------------------------------------

cat("\nComputing mortality multipliers for all scenarios...\n")

# Years for cohort (2023 to 2099 = 77 years)
cohort_years <- cohort_start_year:cohort_end_year

# Storage for multipliers
mult_results <- list()

# Pre-compute temperature to index mapping for fast lookup
temp_to_idx <- function(t) {
  pmax(1, pmin(n_temp, round((t - varbound[1]) / 0.1) + 1))
}

# Function to apply adaptation to excess risk (heat only)
apply_adaptation_vec <- function(rr_vec, temps, mmt, adapt_level) {
  if (adapt_level == 0) return(rr_vec)
  heat_mask <- temps > mmt
  rr_vec[heat_mask] <- 1 + (1 - adapt_level) * (rr_vec[heat_mask] - 1)
  return(rr_vec)
}

# Fast vectorized function to compute daily-step average RR for all ages
# component: "total" (default), "heat" (days > MMT only), or "cold" (days <= MMT only)
compute_daily_avg_rr_all_ages <- function(temps, mmt_vec, adapt_level = 0,
                                          component = rr_component) {
  temps <- temps[!is.na(temps)]
  if (length(temps) == 0) return(rep(NA_real_, length(age_range)))
  
  # Map temperatures to indices (vectorized)
  temp_indices <- temp_to_idx(temps)
  
  # Get RR values for all temperatures and ages at once
  rr_vals <- rr_single_age[temp_indices, , drop = FALSE]
  
  # Apply adaptation and component filtering for each age (vectorized)
  avg_rr <- numeric(length(age_range))
  for (j in seq_along(age_range)) {
    mmt <- mmt_vec[j]
    rr_col <- rr_vals[, j]
    rr_adapted <- apply_adaptation_vec(rr_col, temps, mmt, adapt_level)
    
    # Component filtering: isolate heat or cold contribution
    if (component == "heat") {
      rr_adapted[temps <= mmt] <- 1
    } else if (component == "cold") {
      rr_adapted[temps > mmt] <- 1
    }
    
    avg_rr[j] <- mean(rr_adapted)
  }
  
  return(avg_rr)
}

for (ssp_val in ssp_codes) {
  rcp_lab <- rcp_labels[ssp_val]
  cat(sprintf("\n  Processing %s...\n", rcp_lab))
  
  ssp_data <- proj_data[ssp == ssp_val]
  
  for (adapt_idx in seq_along(adaptation_levels)) {
    adapt_final <- adaptation_levels[adapt_idx]
    adapt_lab <- adaptation_labels[adapt_idx]
    
    cat(sprintf("    Adaptation: %s\n", adapt_lab))
    
    for (yr in cohort_years) {
      # Skip cohort start year (handled separately as baseline_mult)
      if (yr == cohort_start_year) next
      
      year_data <- ssp_data[year == yr]
      if (nrow(year_data) == 0) next
      
      # Compute adaptation level for this year (linear from t0 to tf)
      adapt_t <- ifelse(yr <= t0_adapt, 0,
                        ifelse(yr >= tf_adapt, adapt_final,
                               adapt_final * (yr - t0_adapt) / (tf_adapt - t0_adapt)))
      
      # Pool temperatures from all GCMs (vectorized)
      all_temps <- unlist(year_data[, ..gcm_cols], use.names = FALSE)
      all_temps <- all_temps[!is.na(all_temps)]
      
      # Compute multiplier for all ages at once (vectorized)
      avg_rr_vec <- compute_daily_avg_rr_all_ages(all_temps, mmt_single_age, adapt_t)
      multiplier_vec <- avg_rr_vec / rr_baseline_by_age
      
      # Store results for all ages
      mult_results[[length(mult_results) + 1]] <- data.table(
        year = yr,
        age = age_range,
        ssp = ssp_val,
        rcp = rcp_lab,
        adaptation = adapt_lab,
        avg_rr = avg_rr_vec,
        multiplier = multiplier_vec
      )
    }
  }
}

multipliers <- rbindlist(mult_results)

# Add cohort start year entry
# With a historical baseline, the start year multiplier may be > 1.
# Compute the start year's RR from GCM data for proper normalization.
start_year_data_hist <- proj_data[ssp == "hist" & year == cohort_start_year]
start_year_data_proj <- proj_data[ssp %in% ssp_codes & year == cohort_start_year & year > 2014]
start_year_temps <- c(
  unlist(start_year_data_hist[, ..gcm_cols], use.names = FALSE),
  unlist(start_year_data_proj[, ..gcm_cols], use.names = FALSE)
)
start_year_temps <- start_year_temps[!is.na(start_year_temps)]
rr_start_year <- compute_daily_avg_rr_all_ages(start_year_temps, mmt_single_age, 0)
multiplier_start_year <- rr_start_year / rr_baseline_by_age
names(multiplier_start_year) <- age_range

baseline_mult <- CJ(
  year = cohort_start_year,
  age = age_range,
  ssp = ssp_codes,
  adaptation = adaptation_labels
)
baseline_mult[, rcp := rcp_labels[ssp]]
baseline_mult[, avg_rr := rr_start_year[as.character(age)], by = age]
baseline_mult[, multiplier := multiplier_start_year[as.character(age)], by = age]

cat(sprintf("  Multiplier at cohort start (age 20, %d): %.4f\n",
            cohort_start_year, multiplier_start_year["20"]))

multipliers <- rbind(baseline_mult, multipliers)
setkey(multipliers, ssp, adaptation, year, age)

cat(sprintf("\n  Computed %d multiplier records\n", nrow(multipliers)))

# Save multipliers for reference
fwrite(multipliers, sprintf("results_csv/mortality_multipliers_cohort_%s.csv", city_name_lower))
cat(sprintf("  Saved: results_csv/mortality_multipliers_cohort_%s.csv\n", city_name_lower))

#------------------------------------------------------------------------------
# Compute EPV tables using the multipliers
#------------------------------------------------------------------------------

# Read inputs
mort_proj <- fread(sprintf("data/%s_mortality_projections.csv", city_name_lower))
mort_proj <- mort_proj[age >= 20]
setkey(mort_proj, year, age)

mult_file <- sprintf("results_csv/mortality_multipliers_cohort_%s.csv", city_name_lower)
if (file.exists(mult_file)) multipliers <- fread(mult_file) else multipliers <- NULL

# RCP mapping
rcp_available <- if (!is.null(multipliers)) sort(unique(multipliers$rcp)) else character(0)

# Robust label finder: multipliers file may use labels like 'rcp85', 'RCP7.0',
# '7', etc. Normalize by removing non-digits/dots and match numeric portion.
find_rcp_label <- function(x) {
  if (length(rcp_available) == 0) return(NA_character_)
  norm <- function(s) gsub("[^0-9\\.]", "", as.character(s))
  targ <- norm(x)
  avail_norm <- sapply(rcp_available, norm)
  # exact numeric match first
  idx <- which(avail_norm == targ)
  if (length(idx)) return(rcp_available[idx[1]])
  # partial match fallback
  idx2 <- grep(targ, avail_norm, fixed = TRUE)
  if (length(idx2)) return(rcp_available[idx2[1]])
  return(NA_character_)
}

# Print available labels for debugging when multipliers present
if (length(rcp_available) > 0) cat(sprintf("Available multiplier RCP labels: %s\n", paste(rcp_available, collapse=", ")))

rcp_map <- c("2.6" = find_rcp_label("2.6"),
             "4.5" = find_rcp_label("4.5"),
             "7.0" = find_rcp_label("7.0"),
             "8.5" = find_rcp_label("8.5"))

# adaptation label (use first/0%)
adapt0_lab <- if (exists("adaptation_labels") && length(adaptation_labels) >= 1) adaptation_labels[1] else "0%"

## qx sequence getter
##
## This function returns a finite vector of 1-year death probabilities
## q_{x+k,t+k} for k = 0,1,... given an initial age `age0` and valuation
## year `year0`. It is used to compute annuity and insurance EPVs by
## summing (or truncating) over the sequence.
##
## Important implementation decisions:
## 1) Per-age year clamping
##    - The mortality projection file (`mort_proj`) contains period rates
##      for many years but coverage may differ by age. When the requested
##      year `y = year0 + k` exceeds the last available year for the
##      *specific age* `a = age0 + k`, we clamp `y` to that age-specific
##      last available year. This prevents accidental use of post-data
##      sentinel values (for example projection artifacts beyond 2100)
##      while still using the latest available information for each age.
##
## 2) Multiplier lookup and fallback behavior
##    - If an RCP/adaptation multiplier table (`multipliers`) is provided,
##      we attempt to find a multiplier for the exact (year, age, rcp,
##      adaptation) tuple.
##    - To make scenario sequences robust, we fall back to the last
##      available multiplier for the given `age`, `rcp`, and
##      `adaptation` when an exact-year entry is not found. If there is no
##      multiplier at all for that age/rcp/adaptation, the sequence is
##      truncated (we cannot produce scenario-adjusted qx without data).
##
## 3) Truncation at missing mortality or multiplier data
##    - If mortality projections themselves are missing for a needed
##      (age,year) pair we stop extending the sequence. Similarly, if a
##      scenario multiplier cannot be found even after the fallback, we
##      stop the sequence for that scenario.
##
## 4) Finite truncation window
##    - We still guard the loop with `max_steps` to avoid infinite loops
##      if a data problem occurs; a default of 200 years is chosen to be
##      effectively infinite for EPV calculations but bounded for safety.

get_qx_sequence <- function(age0, year0, rcp_label = NA_character_, adapt_label = NA_character_, max_steps = 200) {
  seq_qx <- numeric(0)
  # precompute the last available year for each age in the mortality file
  max_year_by_age <- mort_proj[, .(ymax = max(year, na.rm = TRUE)), by = age]

  for (k in 0:(max_steps-1)) {
    a <- age0 + k
    y <- year0 + k

    # if we have no projection data for this age at all, stop: nothing to do
    if (!(a %in% max_year_by_age$age)) break
    ymax <- max_year_by_age[age == a, ymax]
    if (is.na(ymax)) break

    # clamp requested year to the last available year for this age
    y_use <- ifelse(y > ymax, ymax, y)

    # fetch the mortality row for (age=a, year=y_use)
    tmp <- mort_proj[year == y_use & age == a]
    if (nrow(tmp) == 0) break

    # extract base values (period qx, mx and ax) from the projections
    qx_base <- tmp$qx[1]
    mx_base <- tmp$mx[1]
    ax_base <- if (!is.null(tmp$ax)) tmp$ax[1] else 0.5

    if (!is.na(rcp_label) && !is.null(multipliers)) {
      # prefer exact-year multiplier for (year=y_use, age=a, rcp, adaptation)
      mtmp <- multipliers[year == y_use & age == a & rcp == rcp_label & adaptation == adapt_label]

      # if exact-year multiplier missing, fall back to the last available
      # multiplier for this age/rcp/adaptation (rather than truncating)
      if (nrow(mtmp) == 0 || is.na(mtmp$multiplier[1])) {
        mtmp2 <- multipliers[age == a & rcp == rcp_label & adaptation == adapt_label]
        if (nrow(mtmp2) == 0) break
        mtmp <- mtmp2[which.max(mtmp2$year)]
      }

      # apply multiplier to central death-rate mx, then convert to qx
      mx_clim <- mx_base * mtmp$multiplier[1]
      qx_clim <- mx_to_qx(mx_clim, ax_base)
      seq_qx <- c(seq_qx, qx_clim)
    } else {
      # base (no-scenario) sequence: use the supplied period qx directly
      seq_qx <- c(seq_qx, qx_base)
    }
  }
  seq_qx
}


# Actuarial functions
# - `annuity_due_epv(qx_vec, i)` computes $\ddot{a}_x$ from a finite vector of
#   year-by-year death probabilities `qx_vec` at annual interest `i`.
#   Implementation detail: we compute cumulative survival probabilities ${}_{k}p_x`
#   as the cumulative product of `1 - q` and weight by powers of the discount
#   factor $v=(1+i)^{-1}$.
annuity_due_epv <- function(qx_vec, i) {
  if (length(qx_vec) == 0) return(NA_real_)
  # Truncate at first NA: missing projections stop the payment stream
  if (any(is.na(qx_vec))) qx_vec <- qx_vec[1:(which(is.na(qx_vec))[1]-1)]
  if (length(qx_vec) == 0) return(NA_real_)
  px <- 1 - qx_vec
  n <- length(qx_vec)
  # {}_k p_x for k=0..n-1 : start with 1 then cumulative products of px
  kpx <- cumprod(c(1, px[-n]))
  ks <- 0:(n-1)
  v <- 1/(1+i)
  sum(v^ks * kpx)
}

# - `insurance_epv(qx_vec, i)` computes the EPV of a unit whole-life insurance
#   (payment at end of year of death) using the same finite `qx_vec`.
insurance_epv <- function(qx_vec, i) {
  if (length(qx_vec) == 0) return(NA_real_)
  if (any(is.na(qx_vec))) qx_vec <- qx_vec[1:(which(is.na(qx_vec))[1]-1)]
  if (length(qx_vec) == 0) return(NA_real_)
  px <- 1 - qx_vec
  n <- length(qx_vec)
  kpx <- cumprod(c(1, px[-n]))
  ks <- 0:(n-1)
  v <- 1/(1+i)
  # v^(k+1) * {}_k p_x * q_{x+k}
  sum(v^(ks+1) * kpx * qx_vec)
}

# Parameters (from config.R with sensible fallbacks)
if (!exists("epv_age_year_ages")) epv_age_year_ages <- c(20, 40, 60)
if (!exists("epv_age_year_years")) epv_age_year_years <- c(2025, 2050)
if (!exists("epv_age_year_interest")) epv_age_year_interest <- 0.00
if (!exists("epv_discount_interests")) epv_discount_interests <- c(0.00, 0.02, 0.04)
if (!exists("epv_discount_age")) epv_discount_age <- 60
if (!exists("epv_discount_year")) epv_discount_year <- 2025

ages <- epv_age_year_ages
years <- epv_age_year_years
rates <- epv_discount_interests

# Build epv_age_year: vary by age and year
epv_age_year <- data.table()
for (age0 in ages) {
  for (year0 in years) {
    for (i in epv_age_year_interest) {
      qx_base_seq <- get_qx_sequence(age0, year0, NA_character_, NA_character_)
      ann_base <- annuity_due_epv(qx_base_seq, i)
      ins_base <- insurance_epv(qx_base_seq, i)
      row_ann <- list(Quantity = sprintf('ddot_a_%d_%d', age0, year0), age = age0, year = year0, i = sprintf('%0.0f%%', i*100), Base = round(ann_base,3))
      row_ins <- list(Quantity = sprintf('A_%d_%d', age0, year0), age = age0, year = year0, i = sprintf('%0.0f%%', i*100), Base = round(ins_base,3))
      for (r in names(rcp_map)) {
        lab <- rcp_map[[r]]
        if (is.na(lab)) {
          row_ann[[r]] <- NA_real_
          row_ins[[r]] <- NA_real_
        } else {
          qx_seq <- get_qx_sequence(age0, year0, lab, adapt0_lab)
          row_ann[[r]] <- round(annuity_due_epv(qx_seq, i), 3)
          row_ins[[r]] <- round(insurance_epv(qx_seq, i), 3)
        }
      }
      epv_age_year <- rbindlist(list(epv_age_year, as.data.table(row_ann), as.data.table(row_ins)), use.names=TRUE, fill=TRUE)
    }
  }
}

# Build epv_discount_rate: vary discount rate for fixed age/year (from config)
age_fix <- epv_discount_age
year_fix <- epv_discount_year
epv_discount_rate <- data.table()
for (i in rates) {
  qx_base_seq <- get_qx_sequence(age_fix, year_fix, NA_character_, NA_character_)
  ann_base <- annuity_due_epv(qx_base_seq, i)
  ins_base <- insurance_epv(qx_base_seq, i)
  row_ann <- list(Quantity = sprintf('ddot_a_%d_%d', age_fix, year_fix), i = sprintf('%0.0f%%', i*100), Base = round(ann_base,3))
  row_ins <- list(Quantity = sprintf('A_%d_%d', age_fix, year_fix), i = sprintf('%0.0f%%', i*100), Base = round(ins_base,3))
  for (r in names(rcp_map)) {
    lab <- rcp_map[[r]]
    if (is.na(lab)) {
      row_ann[[r]] <- NA_real_
      row_ins[[r]] <- NA_real_
    } else {
      qx_seq <- get_qx_sequence(age_fix, year_fix, lab, adapt0_lab)
      row_ann[[r]] <- round(annuity_due_epv(qx_seq, i), 3)
      row_ins[[r]] <- round(insurance_epv(qx_seq, i), 3)
    }
  }
  epv_discount_rate <- rbindlist(list(epv_discount_rate, as.data.table(row_ann), as.data.table(row_ins)), use.names=TRUE, fill=TRUE)
}

# Validate results before writing: ensure RCP columns are fully populated
if (!exists('dir_csv')) dir_csv <- 'results_csv'
if (!dir.exists(dir_csv)) dir.create(dir_csv, recursive = TRUE)

# expected RCP columns in output
rcp_cols <- names(rcp_map)

check_table_complete <- function(dt, dt_name) {
  missing_info <- list()
  for (col in rcp_cols) {
    if (!col %in% names(dt)) {
      missing_info[[col]] <- NA_integer_
    } else {
      missing_info[[col]] <- sum(is.na(dt[[col]]))
    }
  }
  # If any NA counts > 0 or any columns missing (NA in missing_info), abort
  any_missing_counts <- any(unlist(missing_info) > 0, na.rm = TRUE)
  any_col_missing <- any(is.na(unlist(missing_info)))
  if (any_missing_counts || any_col_missing) {
    stop(sprintf(
      "Aborting: missing RCP results in %s. Counts: %s. Check multipliers and input data.",
      dt_name, paste(sprintf("%s=%s", names(missing_info), unlist(missing_info)), collapse = ", ")
    ))
  }
  invisible(TRUE)
}

# run validation on both tables; this will stop execution if any RCP cell is blank
check_table_complete(epv_age_year, "epv_age_year")
check_table_complete(epv_discount_rate, "epv_discount_rate")

# Save outputs (include city prefix to match other outputs)
# use name_city pattern
fname_age_year <- sprintf('epv_age_year_%s.csv', city_name_lower)
fname_discount <- sprintf('epv_discount_rate_%s.csv', city_name_lower)
fwrite(epv_age_year, file.path(dir_csv, fname_age_year))
fwrite(epv_discount_rate, file.path(dir_csv, fname_discount))
cat(sprintf('Wrote %s/%s and %s/%s\n', dir_csv, fname_age_year, dir_csv, fname_discount))

# -----------------------------------------------------------------------------
# LaTeX export
# Read the CSV outputs and render two LaTeX tables following the exact layout
# in `target.tex`. The files written are:
#  - <dir_csv>/epv_discount_rate.tex  (sorted by interest `i`)
#  - <dir_csv>/epv_age_year.tex       (sorted by age, then year)
# The code is flexible to the ages/years selected by the user in `config.R`.
# -----------------------------------------------------------------------------

# Call the helper script to produce LaTeX tables using the CSVs we just wrote.
# Uses Python for robust string handling.
py_script <- file.path("scripts_single_city","csv_to_latex_tables.py")
if (file.exists(py_script)) {
  cmd <- sprintf("python3 %s %s", shQuote(py_script), shQuote(dir_csv))
  system(cmd)
} else {
  cat(sprintf("Helper script not found: %s — skipping LaTeX export\n", py_script))
}

