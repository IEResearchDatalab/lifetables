################################################################################
#
# Compute Mortality Multipliers by Age
#
# Orchestration script: loads temperature data, builds RR basis, computes
# mortality multipliers for all year × component × age combinations.
#
# Depends on: R/utils.R, R/load_data.R, R/load_coefficients.R, R/rr_basis.R
# Expects: config.R already sourced (city_name, city_code, etc. set)
#
################################################################################

library(data.table)
library(arrow)
library(dplyr)
library(dlnm)
library(splines)
library(ggplot2)
library(scales)

cat_step(1, "Loading projected temperature data")

temp_data <- load_projected_temperatures(city_code, gcmexcl = gcmexcl)
proj_data <- temp_data$proj_data
gcm_cols  <- temp_data$gcm_cols

# --- Load seasonal mortality weights ---
sw <- load_seasonal_weights(city_name_lower)

# --- Load and interpolate coefficients ---
cat_step(2, "Loading RR coefficients")

coefs <- load_city_coefficients(city_code)
coefs_single_age <- interpolate_coefs_to_single_age(
	coefs$city, coefs$all,
	agelabs, age_midpoints,
	age_range = 20:100,
	city_code = city_code
)

# Save interpolated coefficients
out_path <- sprintf("results_csv/coefs_%s.csv", city_name_lower)
fwrite(coefs_single_age, out_path)
cat(sprintf("  Saved: %s\n", out_path))

# --- Build basis parameters ---
cat_step(3, "Building basis function parameters")

hist_temps <- extract_hist_temps(proj_data, gcm_cols)
basis_params <- build_basis_params(hist_temps, varfun, vardegree, varper)

# --- Compute RR curves ---
cat_step(4, "Computing RR curves for each age group")

rr_result <- compute_rr_curves(
	coefs$city, agelabs, age_midpoints,
	basis_params$argvar, basis_params$varbound
)

# --- Interpolate RR to single-year ages ---
cat_step(5, "Interpolating RR to single-year ages")

rr_interp <- interpolate_rr_to_single_age(
	rr_result$rr_matrix, rr_result$mmt_vec,
	age_midpoints, age_range = 20:100
)

# --- Pool baseline temperatures ---
cat_step(6, sprintf("Pooling baseline temperatures (%s)", baseline_temp_label))

baseline <- pool_baseline_temperatures(
	proj_data, gcm_cols, ssp_codes, baseline_temp_period
)
# Make available for downstream scripts
baseline_temps_all <- baseline$temps

# --- Compute 97.5th percentile threshold for extreme heat ---
# Used for splitting heat into moderate_heat (MMT–p97.5) and extreme_heat (>p97.5)
extreme_heat_threshold <- quantile(baseline$temps, 0.975, na.rm = TRUE)
cat(sprintf("  Extreme heat threshold (97.5p baseline): %.1f°C\n",
            extreme_heat_threshold))

# --- Target years (visual diagnostics output) ---
target_years <- c(2050, 2075, 2099)
target_ssp   <- "3"  # RCP 7.0
components   <- c("heat", "cold", "total")
age_range    <- 20:100

# --- Pool target-year temperatures ---
cat_step(7, "Pooling target-year temperatures")

target_temps <- list()
target_doys  <- list()
for (yr in target_years) {
	year_data <- proj_data[ssp == target_ssp & year == yr]
	all_temps <- c()
	all_doys  <- c()
	for (gcm_col in gcm_cols) {
		all_temps <- c(all_temps, year_data[[gcm_col]])
		all_doys  <- c(all_doys, year_data$doy)
	}
	valid_yr <- !is.na(all_temps)
	target_temps[[as.character(yr)]] <- all_temps[valid_yr]
	target_doys[[as.character(yr)]]  <- all_doys[valid_yr]
	cat(sprintf("  %d: %d daily values\n", yr, sum(valid_yr)))
}

# --- Compute multipliers ---
cat_step(8, "Computing multipliers for heat / cold / total")

results_list <- list()

for (comp in components) {
	cat(sprintf("  Component: %s\n", comp))

	rr_baseline <- compute_avg_rr_by_age(
		baseline$temps, rr_result$temp_seq,
		rr_interp$rr_single_age, rr_interp$mmt_single_age,
		age_range, component = comp,
		doys = baseline$doys, sw_matrix = sw$sw_matrix
	)

	for (yr in target_years) {
		yr_str <- as.character(yr)
		avg_rr <- compute_avg_rr_by_age(
			target_temps[[yr_str]], rr_result$temp_seq,
			rr_interp$rr_single_age, rr_interp$mmt_single_age,
			age_range, component = comp,
			doys = target_doys[[yr_str]], sw_matrix = sw$sw_matrix
		)
		multiplier <- avg_rr / rr_baseline

		results_list[[length(results_list) + 1]] <- data.table(
			component  = comp,
			year       = yr,
			age        = age_range,
			avg_rr     = avg_rr,
			multiplier = multiplier
		)
	}
}

results <- rbindlist(results_list)
results[, year_label := factor(year)]
results[, component := factor(component, levels = c("heat", "total", "cold"),
                              labels = c("Heat", "Total", "Cold"))]

cat("\nMultiplier Summary:\n")
print(results[, .(min_mult = round(min(multiplier), 4),
                   max_mult = round(max(multiplier), 4),
                   mult_at_65 = round(multiplier[age == 65], 4)),
              by = .(component, year)])

# --- Build cohort multipliers for life-table / EPV integration ---
cat_step(9, "Computing cohort multipliers (ssp x adaptation x year x age)")

apply_adaptation_vec <- function(rr_vec, temps, mmt, adapt_level) {
	if (adapt_level == 0) return(rr_vec)
	heat_mask <- temps > mmt
	rr_vec[heat_mask] <- 1 + (1 - adapt_level) * (rr_vec[heat_mask] - 1)
	rr_vec
}

compute_daily_avg_rr_all_ages <- function(temps, mmt_vec, adapt_level = 0,
	                                      component = "total",
	                                      doys = NULL, sw_matrix = NULL,
	                                      extreme_threshold = NULL) {
	if (length(temps) == 0) return(rep(NA_real_, length(age_range)))
	valid <- !is.na(temps)
	temps <- temps[valid]
	if (!is.null(doys)) doys <- doys[valid]
	if (length(temps) == 0) return(rep(NA_real_, length(age_range)))

	temp_indices <- vapply(temps, function(t) which.min(abs(rr_result$temp_seq - t)), integer(1))
	rr_vals <- rr_interp$rr_single_age[temp_indices, , drop = FALSE]

	avg_rr <- numeric(length(age_range))
	for (j in seq_along(age_range)) {
		mmt <- mmt_vec[j]
		rr_col <- rr_vals[, j]
		rr_adapted <- apply_adaptation_vec(rr_col, temps, mmt, adapt_level)

		if (component == "heat") {
			rr_adapted[temps <= mmt] <- 1
		} else if (component == "cold") {
			rr_adapted[temps > mmt] <- 1
		} else if (component == "extreme_heat") {
			# Temps above 97.5th percentile of baseline only
			thresh <- if (!is.null(extreme_threshold)) extreme_threshold else quantile(temps, 0.975)
			rr_adapted[temps <= thresh] <- 1
		} else if (component == "moderate_heat") {
			# Temps between MMT and 97.5th percentile
			thresh <- if (!is.null(extreme_threshold)) extreme_threshold else quantile(temps, 0.975)
			rr_adapted[temps <= mmt]   <- 1
			rr_adapted[temps > thresh] <- 1
		}

		if (!is.null(sw_matrix) && !is.null(doys)) {
			w <- sw_matrix[as.character(age_range[j]), doys]
			avg_rr[j] <- weighted.mean(rr_adapted, w)
		} else {
			avg_rr[j] <- mean(rr_adapted)
		}
	}

	names(avg_rr) <- as.character(age_range)
	avg_rr
}

# Use total risk for cohort integration (life tables / EPV)
rr_baseline_total <- compute_daily_avg_rr_all_ages(
	baseline$temps,
	rr_interp$mmt_single_age,
	adapt_level = 0,
	component = "total",
	doys = baseline$doys,
	sw_matrix = sw$sw_matrix
)

# Component-specific baselines (for LI decomposition)
cohort_components <- c("total", "extreme_heat", "moderate_heat", "cold")
rr_baseline_by_comp <- list()
for (comp in cohort_components) {
	rr_baseline_by_comp[[comp]] <- compute_daily_avg_rr_all_ages(
		baseline$temps,
		rr_interp$mmt_single_age,
		adapt_level = 0,
		component = comp,
		doys = baseline$doys,
		sw_matrix = sw$sw_matrix,
		extreme_threshold = extreme_heat_threshold
	)
}

cohort_mult_list <- list()
cohort_years <- cohort_start_year:cohort_end_year

for (ssp_val in ssp_codes) {
	ssp_data <- proj_data[ssp == ssp_val]
	for (adapt_idx in seq_along(adaptation_levels)) {
		adapt_final <- adaptation_levels[adapt_idx]
		adapt_lab <- adaptation_labels[adapt_idx]

		for (yr in cohort_years) {
			year_data <- ssp_data[year == yr]
			if (nrow(year_data) == 0) next

			adapt_t <- ifelse(
				yr <= t0_adapt,
				0,
				ifelse(yr >= tf_adapt,
					adapt_final,
					adapt_final * (yr - t0_adapt) / (tf_adapt - t0_adapt)
				)
			)

			all_temps <- unlist(year_data[, ..gcm_cols], use.names = FALSE)
			all_doys <- rep(year_data$doy, length(gcm_cols))
			valid_yr <- !is.na(all_temps)
			all_temps <- all_temps[valid_yr]
			all_doys <- all_doys[valid_yr]

			# Compute per-component multipliers (total used for life tables,
			# extreme_heat/moderate_heat/cold used for LI decomposition)
			for (comp in cohort_components) {
				avg_rr_vec <- compute_daily_avg_rr_all_ages(
					all_temps,
					rr_interp$mmt_single_age,
					adapt_level = if (comp %in% c("extreme_heat", "moderate_heat", "total")) adapt_t else 0,
					component = comp,
					doys = all_doys,
					sw_matrix = sw$sw_matrix,
					extreme_threshold = extreme_heat_threshold
				)

				cohort_mult_list[[length(cohort_mult_list) + 1]] <- data.table(
					ssp        = ssp_val,
					rcp        = rcp_labels[ssp_val],
					adaptation = adapt_lab,
					component  = comp,
					year       = yr,
					age        = age_range,
					avg_rr     = as.numeric(avg_rr_vec),
					multiplier = as.numeric(avg_rr_vec / rr_baseline_by_comp[[comp]])
				)
			}
		}
	}
}

cohort_multipliers <- rbindlist(cohort_mult_list)
setkey(cohort_multipliers, ssp, adaptation, component, year, age)
cat(sprintf("  Cohort multiplier rows: %s\n", format(nrow(cohort_multipliers), big.mark = ",")))

# --- Save ---
cat_step(10, "Saving results")
fwrite(results, sprintf("results_csv/mortality_multiplier_by_age_%s.csv", city_name_lower))
cat(sprintf("  Saved: results_csv/mortality_multiplier_by_age_%s.csv\n", city_name_lower))

# Total-only multipliers for downstream life table / EPV scripts
total_multipliers <- cohort_multipliers[component == "total",
                                        .(ssp, rcp, adaptation, year, age, avg_rr, multiplier)]

# Save per-scenario cohort files (total only, for life table compatibility)
for (ssp_val in ssp_codes) {
	for (adapt_lab in adaptation_labels) {
		scenario_tag <- build_multiplier_scenario_tag(ssp_val, adapt_lab)
		dt_scen <- total_multipliers[ssp == ssp_val & adaptation == adapt_lab]

		# Standardized pattern: mortality_multipliers_<ENTITY>_<SCENARIO>.csv
		std_file <- multiplier_output_file(city_code, scenario_tag)
		fwrite(dt_scen, std_file)
		cat(sprintf("  Saved: %s\n", std_file))

		# Requested cohort pattern: mortality_multipliers_cohort_ssp<ID>_adapt<LEVEL>.csv
		pattern_file <- cohort_multiplier_pattern_file(ssp_val, adapt_lab)
		fwrite(dt_scen, pattern_file)
		cat(sprintf("  Saved: %s\n", pattern_file))
	}
}

# Consolidated total-only cohort multiplier file
all_file <- sprintf("results_csv/mortality_multipliers_%s_cohort_all.csv", city_code)
fwrite(total_multipliers, all_file)
cat(sprintf("  Saved: %s\n", all_file))

# Full component multipliers (total + extreme_heat + moderate_heat + cold) for LI decomposition
comp_file <- sprintf("results_csv/mortality_multipliers_%s_components.csv", city_code)
fwrite(cohort_multipliers, comp_file)
cat(sprintf("  Saved: %s (all %d components)\n", comp_file, length(cohort_components)))

cat("\nMultiplier computation complete.\n")
