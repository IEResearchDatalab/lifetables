################################################################################
#
# Run Pipeline for Multiple Cities
#
# Entry point for the climate-mortality pipeline. Loops over cities,
# computes seasonal weights, mortality multipliers, cohort life tables,
# EPVs, and generates plots for each city.
#
# Usage:
#   Rscript pipeline/run_cities.R
#   Rscript pipeline/run_cities.R --city Bucharest
#   Rscript pipeline/run_cities.R --city=Bucharest
#   Rscript pipeline/run_cities.R --cities=Bucharest,Helsinki
#
################################################################################

# ---- Source shared function modules ----
source("R/utils.R")
source("R/load_data.R")
source("R/load_coefficients.R")
source("R/rr_basis.R")
source("R/epv.R")
source("R/cohort_lifetable.R")

# ---- Cities to process ----
default_cities <- c("Bucharest", "Helsinki", "Rome")

args <- commandArgs(trailingOnly = TRUE)

parse_arg_value <- function(args, flag) {
	idx <- which(args == flag)
	if (length(idx) > 0 && idx[1] < length(args)) {
		return(args[idx[1] + 1])
	}
	pattern <- paste0("^", flag, "=")
	inline <- args[grepl(pattern, args)]
	if (length(inline) > 0) {
		return(sub(pattern, "", inline[1]))
	}
	NULL
}

city_arg <- parse_arg_value(args, "--city")
cities_arg <- parse_arg_value(args, "--cities")

if (!is.null(city_arg) && nzchar(city_arg)) {
	cities <- city_arg
} else if (!is.null(cities_arg) && nzchar(cities_arg)) {
	cities <- trimws(strsplit(cities_arg, ",")[[1]])
	cities <- cities[nzchar(cities)]
} else {
	cities <- default_cities
}

cat(sprintf("Cities to process: %s\n", paste(cities, collapse = ", ")))

for (city_name in cities) {
	cat_header(sprintf("Processing city: %s", city_name))

	# Source config (sets city_code, nuts3_code, etc. based on city_name)
	source("pipeline/config.R")

	# Step 1: Compute seasonal mortality weights
	source("pipeline/compute_seasonal_weights.R")

	# Step 2: Compute mortality multipliers by age
	source("pipeline/compute_multipliers.R")

	# Step 3: Plot multiplier evolution
	source("pipeline/plot_multiplier_evolution.R")

	# Step 3.5: Copy mortality projections with standardized filename
	in_file <- sprintf("data/%s_mortality_projections.csv", city_name_lower)
	out_file <- projection_output_file(city_code)
	if (!file.exists(in_file)) {
		stop(sprintf("Missing source projections file: %s", in_file))
	}
	file.copy(in_file, out_file, overwrite = TRUE)
	cat(sprintf("  Copied projections: %s\n", out_file))

	# Step 4: Compute cohort life tables and financial impact
	source("pipeline/compute_lifetables.R")

	cat(sprintf("\nFinished processing city: %s\n\n", city_name))
}

# ---- Aggregate results across cities ----
source("pipeline/aggregate_results.R")

# ---- Package results ----
zip(zipfile = "results_csv.zip",
    files   = list.files("results_csv", full.names = TRUE))
zip_size <- file.info("results_csv.zip")$size / (1024 * 1024)
cat(sprintf("Created results_csv.zip (%.2f MB)\n", zip_size))

cat_header("PIPELINE COMPLETE")
