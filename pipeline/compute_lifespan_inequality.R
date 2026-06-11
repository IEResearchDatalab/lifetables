################################################################################
#
# Compute Lifespan Inequality (LI) Metrics
#
# Computes lifespan inequality under baseline and climate-adjusted mortality,
# following Aburto et al. (2022) methodology:
#
#   - e(20)    : life expectancy conditional on reaching age 20
#   - SD(20)   : standard deviation of age at death (primary LI metric)
#   - e†(20)   : e-dagger = average years of life lost at death
#   - H(20)    : Keyfitz entropy = e† / e(20)
#
# Also decomposes ΔLI into temperature categories:
#   - extreme_heat (> 97.5th percentile of baseline temperatures)
#   - moderate_heat (MMT to 97.5th percentile)
#   - cold (below MMT)
#
# Outputs:
#   results_csv/lifespan_inequality_<city>.csv        — per-scenario LI metrics
#   results_csv/lifespan_inequality_decomp_<city>.csv — LI decomposition
#   results_csv/lifespan_inequality_sensitivity_<city>.csv — age sensitivity
#   results_csv/lifespan_inequality_all.csv           — combined all cities
#
# Usage:
#   Rscript pipeline/compute_lifespan_inequality.R
#
################################################################################

library(data.table)
library(jsonlite)

# --- Load shared functions ---
source("R/utils.R")
source("R/lifespan_inequality.R")
source("R/cohort_lifetable.R")

cat_header("LIFESPAN INEQUALITY COMPUTATION")

# Load global config constants (not city-specific part)
city_configs_raw <- fromJSON("config_city_codes.json")
city_lookup <- data.table(
	name = names(city_configs_raw),
	code = vapply(city_configs_raw, function(x) x$city_code, character(1))
)

# Constants needed from config (duplicated here to avoid city_name dependency)
ssp_codes         <- c("1", "2", "3")
rcp_labels        <- c("1" = "RCP 2.6", "2" = "RCP 4.5", "3" = "RCP 7.0")
adaptation_levels <- c(0, 0.5, 0.9)
adaptation_labels <- c("0%", "50%", "90%")

cat(sprintf("Cities: %s\n", paste(city_lookup$name, collapse = ", ")))
# --------------------------------------------------------------------------
# Helper: compute LI for a single city
# --------------------------------------------------------------------------
compute_city_li <- function(city_name_val, city_code_val) {

	cat(sprintf("\n--- City: %s (%s) ---\n", city_name_val, city_code_val))
	city_lower <- tolower(city_name_val)

	# --- 1. Load cohort life tables ---
	lt_file <- sprintf("results_csv/cohort_lifetable_climate_%s.csv", city_lower)
	if (!file.exists(lt_file)) {
		message(sprintf("  [SKIP] Life table not found: %s", lt_file))
		return(NULL)
	}
	lt_all <- fread(lt_file)
	setkey(lt_all, rcp, adaptation, age)
	cat(sprintf("  Cohort life table: %d rows, ages %d-%d\n",
	            nrow(lt_all), min(lt_all$age), max(lt_all$age)))

	# --- 2. Compute LI metrics for each scenario ---
	li_summary <- compute_li_all_scenarios(lt_all)
	li_summary[, city_code := city_code_val]
	li_summary[, city_name := city_name_val]

	cat(sprintf("  LI scenarios computed: %d\n", nrow(li_summary)))
	cat(sprintf("  delta_sd range: [%.4f, %.4f] (neg = more equal, pos = less equal)\n",
	            min(li_summary$delta_sd, na.rm = TRUE),
	            max(li_summary$delta_sd, na.rm = TRUE)))

	# --- 3. LI decomposition by temperature component ---
	comp_file <- sprintf("results_csv/mortality_multipliers_%s_components.csv", city_code_val)
	li_decomp <- NULL
	if (file.exists(comp_file)) {
		comp_mult <- fread(comp_file)
		cat(sprintf("  Component multipliers: %d rows, components: %s\n",
		            nrow(comp_mult),
		            paste(unique(comp_mult$component), collapse = ", ")))

		# Get mortality projections for mx_base
		proj_file  <- sprintf("results_csv/mortality_projections_%s.csv", city_lower)
		proj_std   <- sprintf("results_csv/mortality_projections_%s.csv", city_code_val)
		if (file.exists(proj_file)) {
			mort_proj <- fread(proj_file)
		} else if (file.exists(proj_std)) {
			mort_proj <- fread(proj_std)
		} else {
			message("  [SKIP decomp] No mortality projection file found")
			mort_proj <- NULL
		}

		if (!is.null(mort_proj)) {
			mort_proj <- mort_proj[age >= 20]
			setkey(mort_proj, year, age)

			decomp_rows <- list()
			for (ssp_val in ssp_codes) {
				for (adapt_lab in adaptation_labels) {
					# Get life table cohort for this scenario
					lt_sub <- lt_all[rcp == rcp_labels[ssp_val] & adaptation == adapt_lab]
					lt_sub <- lt_sub[order(age)]
					if (nrow(lt_sub) == 0) next

					# Add mx_base from mortality projections (diagonal cohort)
					lt_sub <- merge(lt_sub,
					                mort_proj[, .(year = year, age = age, mx_base_proj = mx)],
					                by = c("age"), all.x = TRUE)
					if (!"mx_base" %in% names(lt_sub)) {
						lt_sub[, mx_base := mx_base_proj]
					}

					# Get component multipliers for this scenario (target years: 2050, 2075, 2099)
					comp_sub <- comp_mult[ssp == ssp_val & adaptation == adapt_lab]
					if (nrow(comp_sub) == 0) next

					# Average component multipliers across years for a snapshot LI decomp
					# (use the full cohort years via nearest target year)
					for (snap_yr in c(2050, 2075, 2099)) {
						lt_yr <- lt_sub[year == snap_yr]
						comp_yr <- comp_sub[year == snap_yr]
						if (nrow(lt_yr) == 0 || nrow(comp_yr) == 0) next

						decomp_r <- compute_li_decomposition(lt_yr, comp_yr)
						decomp_r[, city_code  := city_code_val]
						decomp_r[, city_name  := city_name_val]
						decomp_r[, rcp        := rcp_labels[ssp_val]]
						decomp_r[, adaptation := adapt_lab]
						decomp_r[, year       := snap_yr]
						decomp_rows[[length(decomp_rows) + 1]] <- decomp_r
					}
				}
			}

			if (length(decomp_rows) > 0) {
				li_decomp <- rbindlist(decomp_rows, fill = TRUE)
				cat(sprintf("  LI decomposition rows: %d\n", nrow(li_decomp)))
			}
		}
	} else {
		cat(sprintf("  [INFO] No component multipliers found (%s) — skipping decomposition\n",
		            comp_file))
		cat("         Run pipeline/run_cities.R to generate component multipliers.\n")
	}

	# --- 4. Age-specific SD sensitivity (which ages drive LI change) ---
	# Use baseline scenario (RCP 2.6, 0% adaptation) as reference
	lt_ref <- lt_all[rcp == "RCP 2.6" & adaptation == "0%"]
	lt_ref <- lt_ref[order(age)]
	li_sensitivity <- NULL
	if (nrow(lt_ref) > 0) {
		li_sensitivity <- compute_sd_sensitivity(lt_ref)
		li_sensitivity[, city_code := city_code_val]
		li_sensitivity[, city_name := city_name_val]
	}

	list(summary = li_summary, decomp = li_decomp, sensitivity = li_sensitivity)
}

# --------------------------------------------------------------------------
# Main: process all cities
# --------------------------------------------------------------------------
all_summary    <- list()
all_decomp     <- list()
all_sensitivity <- list()

for (i in seq_len(nrow(city_lookup))) {
	cn <- city_lookup$name[i]
	cc <- city_lookup$code[i]
	tryCatch({
		result <- compute_city_li(cn, cc)
		if (!is.null(result)) {
			if (!is.null(result$summary))     all_summary[[cn]]     <- result$summary
			if (!is.null(result$decomp))      all_decomp[[cn]]      <- result$decomp
			if (!is.null(result$sensitivity)) all_sensitivity[[cn]] <- result$sensitivity

			# Save per-city files
			city_lower <- tolower(cn)
			fwrite(result$summary,
			       sprintf("results_csv/lifespan_inequality_%s.csv", city_lower))
			if (!is.null(result$decomp)) {
				fwrite(result$decomp,
				       sprintf("results_csv/lifespan_inequality_decomp_%s.csv", city_lower))
			}
			if (!is.null(result$sensitivity)) {
				fwrite(result$sensitivity,
				       sprintf("results_csv/lifespan_inequality_sensitivity_%s.csv", city_lower))
			}
			cat(sprintf("  Saved: lifespan_inequality_%s.csv\n", city_lower))
		}
	}, error = function(e) {
		warning(sprintf("Error processing %s: %s", cn, conditionMessage(e)))
	})
}

# --------------------------------------------------------------------------
# Combined output across all cities
# --------------------------------------------------------------------------
if (length(all_summary) > 0) {
	combined <- rbindlist(all_summary, fill = TRUE)
	fwrite(combined, "results_csv/lifespan_inequality_all.csv")
	cat(sprintf("\nSaved: results_csv/lifespan_inequality_all.csv (%d rows, %d cities)\n",
	            nrow(combined), length(all_summary)))
	cat("\nLI Summary (delta_sd by city and RCP):\n")
	print(combined[adaptation == "0%",
	               .(delta_sd = round(mean(delta_sd, na.rm = TRUE), 4),
	                 delta_e0 = round(mean(delta_e0, na.rm = TRUE), 4),
	                 delta_edagger = round(mean(delta_edagger, na.rm = TRUE), 4)),
	               by = .(city_name, rcp)])
}

if (length(all_decomp) > 0) {
	decomp_all <- rbindlist(all_decomp, fill = TRUE)
	fwrite(decomp_all, "results_csv/lifespan_inequality_decomp_all.csv")
	cat(sprintf("Saved: results_csv/lifespan_inequality_decomp_all.csv (%d rows)\n",
	            nrow(decomp_all)))
}

if (length(all_sensitivity) > 0) {
	sens_all <- rbindlist(all_sensitivity, fill = TRUE)
	fwrite(sens_all, "results_csv/lifespan_inequality_sensitivity_all.csv")
	cat(sprintf("Saved: results_csv/lifespan_inequality_sensitivity_all.csv (%d rows)\n",
	            nrow(sens_all)))
}

cat("\nLifespan inequality computation complete.\n")
