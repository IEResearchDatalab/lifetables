#!/usr/bin/env Rscript
# compute_cohort_lifetable_financial.R
#
# Purpose:
# - Compute two concise financial tables (EPV summaries) used in the paper
#   without building full cohort life-tables. The outputs are written as CSV
#   files in `results_csv/`:
#     - `epv_age_year_<city>.csv` : EPVs by chosen ages and years (annuity + insurance)
#     - `epv_discount_rate_<city>.csv` : EPVs for a fixed age/year across discount rates
#
# Extra at the end (NEW):
# - Load ALL `epv_discount_rate_*.csv` tables found in results_csv/ and build
#   a cross-city summary table of % changes vs Base for RCP 4.5 and RCP 7.0:
#     - `epv_city_rcp_summary.csv`
#
# Notes:
# - This script relies on config.R for city selection AND rr_component.
# - IMPORTANT: rr_component controls which mortality multipliers are computed:
#   "total" / "heat" / "cold". Be explicit in logs to avoid "Helsinki incidents".
#
# ------------------------------------------------------------------------------

library(data.table)

#------------------------------------------------------------------------------
# Load configuration (city, labels, EPV table controls, etc.)
#------------------------------------------------------------------------------
source("config.R")

cat("\n============================================================\n")
cat(sprintf("Running city: %s (%s / %s)\n", city_name, city_code, nuts3_code))
cat(sprintf("RR component used for multipliers: %s\n", rr_component))
cat(sprintf("Baseline temperature period: %s\n", baseline_temp_label))
cat("============================================================\n\n")

#------------------------------------------------------------------------------
# Helpers
#------------------------------------------------------------------------------

# Convert central death rate to 1-year death probability
# q = m / (1 + (1-a) m)
mx_to_qx <- function(mx, ax) mx / (1 + (1 - ax) * mx)

#------------------------------------------------------------------------------
# Compute Mortality Multipliers for All Years and Scenarios
#------------------------------------------------------------------------------

cat("Computing mortality multipliers for all scenarios...\n")
cat(sprintf("  City: %s\n", city_name))
cat(sprintf("  rr_component: %s  (NOTE: this can materially change results)\n", rr_component))

# Years for cohort (e.g., 2019..2099)
cohort_years <- cohort_start_year:cohort_end_year

# Storage for multipliers
mult_results <- list()

# Pre-compute temperature to index mapping for fast lookup
# NOTE: temp_to_idx assumes temp_seq grid step is 0.1.
# Ensure consistent with how rr_single_age was built.
temp_to_idx <- function(t) {
  pmax(1, pmin(n_temp, round((t - varbound[1]) / 0.1) + 1))
}

# Function to apply adaptation to excess risk (heat only)
apply_adaptation_vec <- function(rr_vec, temps, mmt, adapt_level) {
  if (adapt_level == 0) return(rr_vec)
  heat_mask <- temps > mmt
  rr_vec[heat_mask] <- 1 + (1 - adapt_level) * (rr_vec[heat_mask] - 1)
  rr_vec
}

# Fast function to compute average RR for all ages from daily temps
# component: "total", "heat", "cold"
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

  avg_rr
}

# --------------------------------------------------------------------------
# MAIN multiplier loop
# --------------------------------------------------------------------------

cat("\nComputing multipliers...\n")

for (ssp_val in ssp_codes) {
  rcp_lab <- rcp_labels[ssp_val]
  cat(sprintf("\n  Scenario: %s | City: %s | rr_component: %s\n", rcp_lab, city_name, rr_component))

  ssp_data <- proj_data[ssp == ssp_val]

  for (adapt_idx in seq_along(adaptation_levels)) {
    adapt_final <- adaptation_levels[adapt_idx]
    adapt_lab <- adaptation_labels[adapt_idx]

    cat(sprintf("    Adaptation: %s\n", adapt_lab))

    for (yr in cohort_years) {
      # Skip the cohort start year for now
      # (we'll add it back in with proper baseline normalization)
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
      avg_rr_vec <- compute_daily_avg_rr_all_ages(all_temps, mmt_single_age, adapt_t, rr_component)
      multiplier_vec <- avg_rr_vec / rr_baseline_by_age

      # Store results for all ages
      mult_results[[length(mult_results) + 1]] <- data.table(
        year = yr,
        age = age_range,
        ssp = ssp_val,
        rcp = rcp_lab,
        adaptation = adapt_lab,
        rr_component = rr_component,   # <- NEW: store component explicitly
        avg_rr = avg_rr_vec,
        multiplier = multiplier_vec
      )
    }
  }
}

multipliers <- rbindlist(mult_results)

# Add cohort start year entry (proper normalization vs baseline)
start_year_data_hist <- proj_data[ssp == "hist" & year == cohort_start_year]
start_year_data_proj <- proj_data[ssp %in% ssp_codes & year == cohort_start_year & year > 2014]
start_year_temps <- c(
  unlist(start_year_data_hist[, ..gcm_cols], use.names = FALSE),
  unlist(start_year_data_proj[, ..gcm_cols], use.names = FALSE)
)
start_year_temps <- start_year_temps[!is.na(start_year_temps)]

rr_start_year <- compute_daily_avg_rr_all_ages(start_year_temps, mmt_single_age, 0, rr_component)
multiplier_start_year <- rr_start_year / rr_baseline_by_age
names(multiplier_start_year) <- age_range

baseline_mult <- CJ(
  year = cohort_start_year,
  age = age_range,
  ssp = ssp_codes,
  adaptation = adaptation_labels
)
baseline_mult[, rcp := rcp_labels[ssp]]
baseline_mult[, rr_component := rr_component] # <- NEW
baseline_mult[, avg_rr := rr_start_year[as.character(age)], by = age]
baseline_mult[, multiplier := multiplier_start_year[as.character(age)], by = age]

cat(sprintf("\n  Multiplier at cohort start (age 20, %d) [%s | %s]: %.4f\n",
            cohort_start_year, city_name, rr_component, multiplier_start_year["20"]))

multipliers <- rbind(baseline_mult, multipliers, fill = TRUE)
setkey(multipliers, ssp, adaptation, year, age)

cat(sprintf("\n  Computed %d multiplier records for %s (%s)\n", nrow(multipliers), city_name, rr_component))

# Save multipliers for reference (include rr_component in filename to avoid mix-ups)
mult_file_out <- sprintf("results_csv/mortality_multipliers_cohort_%s_%s.csv", city_name_lower, rr_component)
fwrite(multipliers, mult_file_out)
cat(sprintf("  Saved: %s\n", mult_file_out))

#------------------------------------------------------------------------------
# Compute EPV tables using the multipliers
#------------------------------------------------------------------------------

cat("\nComputing EPV tables...\n")
cat(sprintf("  City: %s | rr_component: %s\n", city_name, rr_component))

mort_proj <- fread(sprintf("data/%s_mortality_projections.csv", city_name_lower))
mort_proj <- mort_proj[age >= 20]
setkey(mort_proj, year, age)

# Load multipliers for this city+component (the file we just wrote)
multipliers <- fread(mult_file_out)

# RCP mapping
rcp_available <- sort(unique(multipliers$rcp))

# Robust label finder
find_rcp_label <- function(x) {
  if (length(rcp_available) == 0) return(NA_character_)
  norm <- function(s) gsub("[^0-9\\.]", "", as.character(s))
  targ <- norm(x)
  avail_norm <- sapply(rcp_available, norm)
  idx <- which(avail_norm == targ)
  if (length(idx)) return(rcp_available[idx[1]])
  idx2 <- grep(targ, avail_norm, fixed = TRUE)
  if (length(idx2)) return(rcp_available[idx2[1]])
  NA_character_
}

cat(sprintf("Available multiplier RCP labels: %s\n", paste(rcp_available, collapse = ", ")))

rcp_map <- c("2.6" = find_rcp_label("2.6"),
             "4.5" = find_rcp_label("4.5"),
             "7.0" = find_rcp_label("7.0"),
             "8.5" = find_rcp_label("8.5"))

# adaptation label (use first/0%)
adapt0_lab <- if (exists("adaptation_labels") && length(adaptation_labels) >= 1) adaptation_labels[1] else "0%"

# qx sequence getter
get_qx_sequence <- function(age0, year0, rcp_label = NA_character_, adapt_label = NA_character_, max_steps = 200) {
  seq_qx <- numeric(0)
  # precompute the last available year for each age in the mortality file
  max_year_by_age <- mort_proj[, .(ymax = max(year, na.rm = TRUE)), by = age]

  for (k in 0:(max_steps - 1)) {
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
annuity_due_epv <- function(qx_vec, i) {
  if (length(qx_vec) == 0) return(NA_real_)
  if (any(is.na(qx_vec))) qx_vec <- qx_vec[1:(which(is.na(qx_vec))[1] - 1)]
  if (length(qx_vec) == 0) return(NA_real_)
  px <- 1 - qx_vec
  n <- length(qx_vec)
  kpx <- cumprod(c(1, px[-n]))
  ks <- 0:(n - 1)
  v <- 1 / (1 + i)
  sum(v^ks * kpx)
}

insurance_epv <- function(qx_vec, i) {
  if (length(qx_vec) == 0) return(NA_real_)
  if (any(is.na(qx_vec))) qx_vec <- qx_vec[1:(which(is.na(qx_vec))[1] - 1)]
  if (length(qx_vec) == 0) return(NA_real_)
  px <- 1 - qx_vec
  n <- length(qx_vec)
  kpx <- cumprod(c(1, px[-n]))
  ks <- 0:(n - 1)
  v <- 1 / (1 + i)
  sum(v^(ks + 1) * kpx * qx_vec)
}

# Parameters (from config.R with sensible fallbacks)
if (!exists("epv_age_year_ages")) epv_age_year_ages <- c(20, 40, 60)
if (!exists("epv_age_year_years")) epv_age_year_years <- c(2025, 2050)
if (!exists("epv_age_year_interest")) epv_age_year_interest <- 0.00
if (!exists("epv_discount_interests")) epv_discount_interests <- c(0.00, 0.02, 0.04)
if (!exists("epv_discount_age")) epv_discount_age <- 60
if (!exists("epv_discount_year")) epv_discount_year <- 2025

ages  <- epv_age_year_ages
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

      row_ann <- list(
        Quantity = sprintf("ddot_a_%d_%d", age0, year0),
        age = age0, year = year0, i = sprintf("%0.0f%%", i * 100),
        Base = round(ann_base, 3)
      )

      row_ins <- list(
        Quantity = sprintf("A_%d_%d", age0, year0),
        age = age0, year = year0, i = sprintf("%0.0f%%", i * 100),
        Base = round(ins_base, 3)
      )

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

      epv_age_year <- rbindlist(list(epv_age_year, as.data.table(row_ann), as.data.table(row_ins)),
                                use.names = TRUE, fill = TRUE)
    }
  }
}

# Build epv_discount_rate: vary discount rate for fixed age/year
age_fix  <- epv_discount_age
year_fix <- epv_discount_year

epv_discount_rate <- data.table()
for (i in rates) {
  qx_base_seq <- get_qx_sequence(age_fix, year_fix, NA_character_, NA_character_)
  ann_base <- annuity_due_epv(qx_base_seq, i)
  ins_base <- insurance_epv(qx_base_seq, i)

  row_ann <- list(
    Quantity = sprintf("ddot_a_%d_%d", age_fix, year_fix),
    i = sprintf("%0.0f%%", i * 100),
    Base = round(ann_base, 3)
  )

  row_ins <- list(
    Quantity = sprintf("A_%d_%d", age_fix, year_fix),
    i = sprintf("%0.0f%%", i * 100),
    Base = round(ins_base, 3)
  )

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

  epv_discount_rate <- rbindlist(list(epv_discount_rate, as.data.table(row_ann), as.data.table(row_ins)),
                                 use.names = TRUE, fill = TRUE)
}

#------------------------------------------------------------------------------
# Validation and save outputs
#------------------------------------------------------------------------------

if (!exists("dir_csv")) dir_csv <- "results_csv"
if (!dir.exists(dir_csv)) dir.create(dir_csv, recursive = TRUE)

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

check_table_complete(epv_age_year, "epv_age_year")
check_table_complete(epv_discount_rate, "epv_discount_rate")

fname_age_year <- sprintf("epv_age_year_%s.csv", city_name_lower)
fname_discount <- sprintf("epv_discount_rate_%s.csv", city_name_lower)

fwrite(epv_age_year, file.path(dir_csv, fname_age_year))
fwrite(epv_discount_rate, file.path(dir_csv, fname_discount))

cat(sprintf("\nWrote %s/%s and %s/%s\n", dir_csv, fname_age_year, dir_csv, fname_discount))
cat(sprintf("Reminder: These EPV tables correspond to City=%s and rr_component=%s\n\n", city_name, rr_component))

#------------------------------------------------------------------------------
# EXTRA (NEW): Cross-city summary table from ALL available epv_discount_rate_*.csv
#
# Produces a table like:
# Product | City | RCP 4.5 | RCP 7.0
# where the RCP columns are % change vs Base (e.g., -0.08%)
#------------------------------------------------------------------------------

cat("Building cross-city EPV summary table from all cities found in results_csv/ ...\n")

# Find all cities with epv_discount_rate tables
discount_files <- list.files(dir_csv, pattern = "^epv_discount_rate_.*\\.csv$", full.names = TRUE)
if (length(discount_files) == 0) {
  warning(sprintf("No epv_discount_rate_*.csv files found in %s. Skipping summary.", dir_csv))
} else {

  # Choose which interest row to use:
  # Prefer 2% if available, otherwise take the first row's i.
  preferred_i <- "2%"

  parse_city_from_filename <- function(f) {
    # epv_discount_rate_<city>.csv
    sub("^epv_discount_rate_(.*)\\.csv$", "\\1", basename(f))
  }

  pct_fmt <- function(x) sprintf("%+.2f%%", 100 * x)

  summary_rows <- list()

  for (f in discount_files) {
    city <- parse_city_from_filename(f)
    dt <- fread(f)

    # If the table doesn't have required cols, skip gracefully
    needed <- c("Quantity", "i", "Base", "2.6", "4.5", "7.0", "8.5")
    if (!all(needed %in% names(dt))) {
      warning(sprintf("Skipping %s (missing columns). Found: %s", basename(f), paste(names(dt), collapse = ", ")))
      next
    }

    # pick interest rate row
    if (preferred_i %in% dt$i) {
      dt_i <- dt[i == preferred_i]
    } else {
      dt_i <- dt[i == dt$i[1]]
      warning(sprintf("City %s: preferred i=%s not found; using i=%s instead.", city, preferred_i, dt_i$i[1]))
    }

    # Ann (ddot_a_*) row
    ann <- dt_i[grepl("^ddot_a_", Quantity)]
    ins <- dt_i[grepl("^A_", Quantity)]

    if (nrow(ann) == 0 || nrow(ins) == 0) {
      warning(sprintf("City %s: could not find both annuity and insurance rows in %s", city, basename(f)))
      next
    }

    # Use first match (there should typically be exactly 1 per i)
    ann <- ann[1]
    ins <- ins[1]

    ann_26 <- (ann[["2.6"]] - ann[["Base"]]) / ann[["Base"]]
    ann_45 <- (ann[["4.5"]] - ann[["Base"]]) / ann[["Base"]]
    ann_70 <- (ann[["7.0"]] - ann[["Base"]]) / ann[["Base"]]
    ann_85 <- (ann[["8.5"]] - ann[["Base"]]) / ann[["Base"]]
    ins_26 <- (ins[["2.6"]] - ins[["Base"]]) / ins[["Base"]]
    ins_45 <- (ins[["4.5"]] - ins[["Base"]]) / ins[["Base"]]
    ins_70 <- (ins[["7.0"]] - ins[["Base"]]) / ins[["Base"]]
    ins_85 <- (ins[["8.5"]] - ins[["Base"]]) / ins[["Base"]]

    summary_rows[[length(summary_rows) + 1]] <- data.table(
      Product = "Annuity",
      City = tools::toTitleCase(city),
      `RCP 2.6` = pct_fmt(ann_26),
      `RCP 4.5` = pct_fmt(ann_45),
      `RCP 7.0` = pct_fmt(ann_70),
      `RCP 8.5` = pct_fmt(ann_85)
    )

    summary_rows[[length(summary_rows) + 1]] <- data.table(
      Product = "Insurance",
      City = tools::toTitleCase(city),
      `RCP 2.6` = pct_fmt(ins_26),
      `RCP 4.5` = pct_fmt(ins_45),
      `RCP 7.0` = pct_fmt(ins_70),
      `RCP 8.5` = pct_fmt(ins_85)
    )
  }

  epv_city_rcp_summary <- rbindlist(summary_rows, fill = TRUE)

  # Order: Annuity then Insurance, and City alphabetical within product
  epv_city_rcp_summary[, Product := factor(Product, levels = c("Annuity", "Insurance"))]
  setorder(epv_city_rcp_summary, Product, City)

  out_summary <- file.path(dir_csv, "epv_city_rcp_summary.csv")
  fwrite(epv_city_rcp_summary, out_summary)

  cat(sprintf("Saved cross-city summary: %s\n", out_summary))
  cat("Preview:\n")
  print(epv_city_rcp_summary)
}

# -----------------------------------------------------------------------------
# LaTeX export
# -----------------------------------------------------------------------------
py_script <- file.path("scripts_single_city", "csv_to_latex_tables.py")
if (file.exists(py_script)) {
  cmd <- sprintf("python3 %s %s", shQuote(py_script), shQuote(dir_csv))
  system(cmd)
} else {
  cat(sprintf("Helper script not found: %s — skipping LaTeX export\n", py_script))
}