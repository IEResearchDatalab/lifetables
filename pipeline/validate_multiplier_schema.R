################################################################################
#
# Validate cohort multiplier schema
#
# Checks scenario-level multiplier files for required schema and key integrity.
#
# Run:
#   Rscript pipeline/validate_multiplier_schema.R
#
################################################################################

library(data.table)

required_cols <- c("ssp", "adaptation", "year", "age", "multiplier")

scenario_files_std <- list.files(
  "results_csv",
  pattern = "^mortality_multipliers_.*_cohort_ssp[0-9]+_adapt[0-9]+\\.csv$",
  full.names = TRUE
)
scenario_files_req <- list.files(
  "results_csv",
  pattern = "^mortality_multipliers_cohort_ssp[0-9]+_adapt[0-9]+\\.csv$",
  full.names = TRUE
)

files <- unique(c(scenario_files_std, scenario_files_req))
if (length(files) == 0) {
  stop("No cohort scenario multiplier files found in results_csv/")
}

cat(sprintf("Validating %d multiplier files...\n", length(files)))

n_failed <- 0L
for (f in files) {
  dt <- fread(f)
  missing_cols <- setdiff(required_cols, names(dt))
  if (length(missing_cols) > 0) {
    cat(sprintf("[FAIL] %s missing columns: %s\n", basename(f), paste(missing_cols, collapse = ", ")))
    n_failed <- n_failed + 1L
    next
  }

  if (nrow(dt) == 0L) {
    cat(sprintf("[FAIL] %s has no rows\n", basename(f)))
    n_failed <- n_failed + 1L
    next
  }

  na_bad <- dt[is.na(ssp) | is.na(adaptation) | is.na(year) | is.na(age) | is.na(multiplier)]
  if (nrow(na_bad) > 0L) {
    cat(sprintf("[FAIL] %s has %d rows with missing key/schema values\n", basename(f), nrow(na_bad)))
    n_failed <- n_failed + 1L
    next
  }

  dup <- dt[, .N, by = .(ssp, adaptation, year, age)][N > 1]
  if (nrow(dup) > 0L) {
    cat(sprintf("[FAIL] %s has duplicate (ssp, adaptation, year, age) keys\n", basename(f)))
    n_failed <- n_failed + 1L
    next
  }

  bad_mult <- dt[multiplier <= 0]
  if (nrow(bad_mult) > 0L) {
    cat(sprintf("[FAIL] %s has non-positive multipliers (%d rows)\n", basename(f), nrow(bad_mult)))
    n_failed <- n_failed + 1L
    next
  }

  cat(sprintf("[OK]   %s (%d rows)\n", basename(f), nrow(dt)))
}

if (n_failed > 0L) {
  stop(sprintf("Schema validation failed for %d files", n_failed))
}

cat("All multiplier schema checks passed.\n")
