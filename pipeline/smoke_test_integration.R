################################################################################
#
# Pipeline integration smoke test
#
# Validates minimal integration contracts between multipliers and life-table
# inputs for at least one configured city.
#
# Run:
#   Rscript pipeline/smoke_test_integration.R
#
################################################################################

library(data.table)
library(jsonlite)

city_configs <- fromJSON("config_city_codes.json")
ssp_codes <- c("1", "2", "3")
adaptation_labels <- c("0%", "50%", "90%")

sanitize_adaptation_label <- function(adapt_lab) gsub("[^0-9]", "", adapt_lab)
build_multiplier_scenario_tag <- function(ssp_val, adapt_lab) {
  sprintf("cohort_ssp%s_adapt%s", ssp_val, sanitize_adaptation_label(adapt_lab))
}
multiplier_output_file <- function(entity, scenario_tag) {
  sprintf("results_csv/mortality_multipliers_%s_%s.csv", entity, scenario_tag)
}
projection_output_file <- function(city_id) {
  sprintf("results_csv/mortality_projections_%s.csv", city_id)
}

passed_city <- FALSE

for (city_name in names(city_configs)) {
  city_code <- city_configs[[city_name]]$city_code
  proj_file <- projection_output_file(city_code)
  if (!file.exists(proj_file)) next

  scen_file <- multiplier_output_file(city_code, build_multiplier_scenario_tag("1", "0%"))
  if (!file.exists(scen_file)) next

  mort_proj <- fread(proj_file)
  mult <- fread(scen_file)

  if (!all(c("year", "age") %in% names(mort_proj))) {
    cat(sprintf("[FAIL] %s projection file missing year/age columns\n", city_code))
    next
  }
  if (!all(c("year", "age", "ssp", "adaptation", "multiplier") %in% names(mult))) {
    cat(sprintf("[FAIL] %s multiplier file missing expected columns\n", city_code))
    next
  }

  mort_proj <- mort_proj[age >= 20]
  mult <- mult[ssp == "1" & adaptation == "0%"]

  overlap <- merge(
    mort_proj[, .(year, age)],
    mult[, .(year, age, multiplier)],
    by = c("year", "age")
  )

  if (nrow(overlap) == 0L) {
    cat(sprintf("[FAIL] %s has no overlapping (year, age) rows between projections and multipliers\n", city_code))
    next
  }

  if (any(is.na(overlap$multiplier))) {
    cat(sprintf("[FAIL] %s overlap contains missing multipliers\n", city_code))
    next
  }

  cat(sprintf("[OK]   %s integration smoke test passed (%d overlapping rows)\n", city_code, nrow(overlap)))
  passed_city <- TRUE
  break
}

if (!passed_city) {
  stop("No city passed smoke-test prerequisites (missing standardized projections/multipliers or invalid overlap)")
}

cat("Integration smoke test passed.\n")
