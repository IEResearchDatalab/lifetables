################################################################################
#
# Plot Lifespan Inequality under Climate Change
#
# Three publication-quality figures based on Aburto et al. (2022) methodology:
#
# Fig 1: ΔSD and Δe† by scenario and city
#   - Each city × RCP combination shown across cohort
#   - Faceted by metric (SD, e-dagger, Δe₀)
#   - Colored by RCP scenario
#   - Adaptation levels as line type
#
# Fig 2: Age-specific sensitivity to climate mortality (the threshold concept)
#   - Shows at what ages climate-driven mortality INCREASES vs DECREASES LI
#   - Threshold = mean age at death (life expectancy)
#   - Climate multiplier profile overlaid to show where exposure is concentrated
#
# Fig 3: Temperature category decomposition of ΔLI
#   - How much of ΔSD comes from extreme heat vs moderate heat vs cold
#   - Stacked bars or diverging chart by city
#   - Adaptation effect on each category
#
# Inputs:
#   results_csv/lifespan_inequality_all.csv
#   results_csv/lifespan_inequality_decomp_all.csv
#   results_csv/lifespan_inequality_sensitivity_all.csv
#   results_csv/mortality_multipliers_<CITYID>_cohort_all.csv
#
# Outputs:
#   plots/li_scenario_comparison.{pdf,png}
#   plots/li_age_sensitivity_threshold.{pdf,png}
#   plots/li_temperature_decomposition.{pdf,png}
#
# Usage:
#   Rscript pipeline/plot_lifespan_inequality.R
#
################################################################################

library(data.table)
library(ggplot2)
library(patchwork)
library(scales)

# IE SciTech palette
COL_RCP26  <- "#2A5C8A"   # cool blue
COL_RCP45  <- "#4DAF4A"   # safe green
COL_RCP70  <- "#E41A1C"   # alert red
COL_ADAPT  <- "#F0A500"   # warm amber (adaptation)
COL_COLD   <- "#4393C3"   # cold blue (temperature)
COL_MODHEAT <- "#FC8D59"  # moderate heat orange
COL_EXHEAT  <- "#D73027"  # extreme heat red

RCP_COLS <- c("RCP 2.6" = COL_RCP26, "RCP 4.5" = COL_RCP45, "RCP 7.0" = COL_RCP70)
ADAPT_LTYS <- c("0%" = "solid", "50%" = "dashed", "90%" = "dotted")

# Helper: save PDF and PNG
save_plot <- function(p, stem, width = 12, height = 7, dpi = 300) {
	ggsave(paste0("plots/", stem, ".pdf"), p, width = width, height = height, device = "pdf")
	ggsave(paste0("plots/", stem, ".png"), p, width = width, height = height, dpi = dpi)
	cat(sprintf("  Saved: %s (.pdf + .png)\n", stem))
}

# --- Load data ---
cat("Loading lifespan inequality data...\n")

li_file <- "results_csv/lifespan_inequality_all.csv"
if (!file.exists(li_file)) {
	stop("Missing LI data. Run: Rscript pipeline/compute_lifespan_inequality.R")
}
li <- fread(li_file)
cat(sprintf("  LI data: %d rows, %d cities\n", nrow(li), length(unique(li$city_name))))

sens_file <- "results_csv/lifespan_inequality_sensitivity_all.csv"
sens <- if (file.exists(sens_file)) fread(sens_file) else NULL

decomp_file <- "results_csv/lifespan_inequality_decomp_all.csv"
decomp <- if (file.exists(decomp_file)) fread(decomp_file) else NULL

# Order adaptation factor
li[, adaptation := factor(adaptation, levels = c("0%", "50%", "90%"))]
li[, rcp := factor(rcp, levels = c("RCP 2.6", "RCP 4.5", "RCP 7.0"))]
li[, city_name := factor(city_name)]

# ============================================================
# Fig 1: Scenario comparison — ΔSD, Δe†, Δe₀ by city × RCP
# ============================================================
cat("\nFig 1: Scenario comparison across cities...\n")

# Melt to long format for faceting
li_long <- melt(li,
	id.vars = c("city_name", "rcp", "adaptation"),
	measure.vars = c("delta_sd", "delta_edagger", "delta_e0"),
	variable.name = "metric",
	value.name = "delta"
)
li_long[, metric_label := factor(metric,
	levels = c("delta_sd", "delta_edagger", "delta_e0"),
	labels = c(
		"\u0394 SD (years)\nSD of age at death",
		"\u0394 e\u2020 (years)\nAvg. years lost at death",
		"\u0394 e\u2080 (years)\nLife expectancy change"
	)
)]

fig1 <- ggplot(li_long[adaptation == "0%"],
               aes(x = city_name, y = delta, colour = rcp, group = rcp)) +
	geom_hline(yintercept = 0, linetype = "dashed", colour = "grey50", linewidth = 0.4) +
	geom_point(size = 2.5, position = position_dodge(width = 0.5)) +
	geom_linerange(
		data = li_long[adaptation == "0%"][, .(
			delta_min = min(delta, na.rm = TRUE),
			delta_max = max(delta, na.rm = TRUE)
		), by = .(city_name, rcp, metric_label)],
		aes(ymin = delta_min, ymax = delta_max, x = city_name, colour = rcp, group = rcp),
		position = position_dodge(width = 0.5),
		linewidth = 0.8
	) +
	facet_wrap(~ metric_label, scales = "free_y", ncol = 1,
	           strip.position = "left") +
	scale_colour_manual("Scenario", values = RCP_COLS) +
	labs(
		title = "Climate Change Impact on Lifespan Inequality",
		subtitle = "Cohort born 1999, no adaptation (0%). Positive = more unequal, negative = more equal.",
		x = NULL, y = NULL
	) +
	theme_bw(base_size = 11) +
	theme(
		strip.placement     = "outside",
		strip.text          = element_text(size = 9, face = "bold"),
		strip.background    = element_blank(),
		axis.text.x         = element_text(angle = 30, hjust = 1),
		legend.position     = "top",
		panel.grid.minor    = element_blank()
	)

save_plot(fig1, "li_scenario_comparison", width = 10, height = 10)

# Also: with adaptation comparison (all 3 levels, for one city or all)
fig1b <- ggplot(li_long[metric == "delta_sd"],
                aes(x = adaptation, y = delta, colour = rcp,
                    group = interaction(rcp, adaptation))) +
	geom_hline(yintercept = 0, linetype = "dashed", colour = "grey50", linewidth = 0.4) +
	geom_point(size = 2.5, position = position_dodge(width = 0.4)) +
	facet_wrap(~ city_name, ncol = 4) +
	scale_colour_manual("Scenario", values = RCP_COLS) +
	labs(
		title = "ΔSD of Age at Death: Adaptation Effect by City",
		subtitle = "SD change vs. no-climate baseline. Adaptation reduces heat risk.",
		x = "Adaptation level", y = "ΔSD (years)"
	) +
	theme_bw(base_size = 10) +
	theme(
		legend.position  = "top",
		panel.grid.minor = element_blank(),
		strip.background = element_rect(fill = "grey95")
	)

save_plot(fig1b, "li_adaptation_effect", width = 14, height = 8)

# ============================================================
# Fig 2: Age-specific sensitivity — the threshold concept
# ============================================================
cat("\nFig 2: Age sensitivity threshold...\n")

if (!is.null(sens) && nrow(sens) > 0) {

	# Load multiplier by age (at one target year/scenario) for overlay
	mult_files <- list.files("results_csv", pattern = "_cohort_all\\.csv$", full.names = TRUE)
	mult_overlay <- tryCatch({
		mults <- lapply(mult_files, function(f) {
			dt <- fread(f)
			# Extract city code from filename
			city_c <- gsub(".*mortality_multipliers_(.+)_cohort_all.*", "\\1", basename(f))
			dt[, city_code := city_c]
			dt
		})
		rbindlist(mults, fill = TRUE)[year == 2075 & rcp == "RCP 7.0" & adaptation == "0%"]
	}, error = function(e) NULL)

	# Merge sensitivity with city metadata
	if (!is.null(mult_overlay) && nrow(mult_overlay) > 0) {
		# Match city codes
		city_map <- data.table(
			city_code = city_configs$code,
			city_name = city_configs$name
		)
		mult_overlay <- merge(mult_overlay, city_map, by = "city_code", all.x = TRUE)

		sens_with_mult <- merge(
			sens,
			mult_overlay[, .(city_name, age, multiplier_2075 = multiplier - 1)],
			by = c("city_name", "age"), all.x = TRUE
		)

		# Normalize sensitivity to [-1, 1] for comparison
		sens_with_mult[, sens_norm := sensitivity / max(abs(sensitivity), na.rm = TRUE),
		               by = city_name]

		fig2_data <- sens_with_mult[!is.na(city_name)]

		fig2 <- ggplot(fig2_data, aes(x = age)) +
			# Sensitivity profile: positive = increases LI, negative = decreases LI
			geom_ribbon(aes(ymin = pmin(sens_norm, 0), ymax = 0), fill = "#4393C3", alpha = 0.35) +
			geom_ribbon(aes(ymin = 0, ymax = pmax(sens_norm, 0)), fill = "#D73027", alpha = 0.35) +
			geom_line(aes(y = sens_norm), linewidth = 0.6, colour = "grey20") +
			# LE threshold line
			geom_vline(aes(xintercept = mean_age), colour = "#F0A500",
			           linetype = "dashed", linewidth = 0.8) +
			# Multiplier profile (scaled to axis range for overlay)
			geom_line(aes(y = multiplier_2075 * 10), colour = "#E41A1C",
			          linewidth = 0.5, linetype = "solid", alpha = 0.7) +
			facet_wrap(~ city_name, ncol = 4) +
			scale_y_continuous(
				name = "SD sensitivity (scaled)",
				sec.axis = sec_axis(~ . / 10, name = "Climate multiplier − 1 (2075, RCP 7.0)")
			) +
			scale_x_continuous(breaks = c(20, 40, 60, 80, 100)) +
			labs(
				title = "Age-Specific Sensitivity of Lifespan Inequality to Climate Mortality",
				subtitle = paste0(
					"Red fill: mortality change at this age WIDENS inequality (age < mean age at death).\n",
					"Blue fill: mortality change at this age NARROWS inequality (age > mean age at death).\n",
					"Amber dashed: life expectancy threshold. Red line: climate mortality profile (2075, RCP 7.0)."
				),
				x = "Age (years)"
			) +
			theme_bw(base_size = 10) +
			theme(
				strip.background    = element_rect(fill = "grey95"),
				panel.grid.minor    = element_blank(),
				legend.position     = "none",
				plot.subtitle       = element_text(size = 8, colour = "grey40")
			)
	} else {
		# Fallback: sensitivity only, no multiplier overlay
		fig2 <- ggplot(sens, aes(x = age)) +
			geom_ribbon(aes(ymin = pmin(sensitivity, 0), ymax = 0), fill = "#4393C3", alpha = 0.4) +
			geom_ribbon(aes(ymin = 0, ymax = pmax(sensitivity, 0)), fill = "#D73027", alpha = 0.4) +
			geom_line(aes(y = sensitivity), linewidth = 0.6) +
			geom_vline(aes(xintercept = mean_age), colour = "#F0A500",
			           linetype = "dashed", linewidth = 0.8) +
			facet_wrap(~ city_name, ncol = 4) +
			labs(
				title = "Age-Specific Sensitivity of Lifespan Inequality",
				subtitle = "Red: widens LI. Blue: narrows LI. Amber: life expectancy threshold.",
				x = "Age (years)", y = "SD sensitivity"
			) +
			theme_bw(base_size = 10) +
			theme(strip.background = element_rect(fill = "grey95"),
			      panel.grid.minor = element_blank())
	}

	save_plot(fig2, "li_age_sensitivity_threshold", width = 14, height = 8)
} else {
	cat("  [SKIP] No sensitivity data available.\n")
}

# ============================================================
# Fig 3: Temperature category decomposition of ΔLI
# ============================================================
cat("\nFig 3: Temperature decomposition of ΔLI...\n")

if (!is.null(decomp) && nrow(decomp) > 0) {
	decomp[, city_name := factor(city_name)]
	decomp[, rcp := factor(rcp, levels = c("RCP 2.6", "RCP 4.5", "RCP 7.0"))]
	decomp[, adaptation := factor(adaptation, levels = c("0%", "50%", "90%"))]
	decomp[, component := factor(component,
		levels = c("cold", "moderate_heat", "extreme_heat", "total"),
		labels = c("Cold", "Moderate heat\n(MMT–97.5p)", "Extreme heat\n(>97.5p)", "Total")
	)]

	# Focus on ΔSD decomposition at year 2075, no adaptation
	decomp_sub <- decomp[year == 2075 & adaptation == "0%" & component != "Total"]

	fig3a <- ggplot(decomp_sub, aes(x = city_name, y = delta_sd, fill = component)) +
		geom_col(position = "stack", width = 0.7) +
		geom_hline(yintercept = 0, colour = "grey20", linewidth = 0.4) +
		facet_wrap(~ rcp, ncol = 3) +
		scale_fill_manual(
			"Temperature\ncategory",
			values = c(
				"Cold"               = COL_COLD,
				"Moderate heat\n(MMT–97.5p)" = COL_MODHEAT,
				"Extreme heat\n(>97.5p)"     = COL_EXHEAT
			)
		) +
		labs(
			title = "Decomposition of ΔSD by Temperature Category (2075)",
			subtitle = "Positive = widens lifespan inequality; negative = narrows inequality. No adaptation.",
			x = NULL, y = "ΔSD (years)"
		) +
		theme_bw(base_size = 10) +
		theme(
			axis.text.x      = element_text(angle = 30, hjust = 1),
			strip.background = element_rect(fill = "grey95"),
			panel.grid.minor = element_blank(),
			legend.position  = "right"
		)

	# Over time: how decomposition shifts across 2050/2075/2099
	decomp_time <- decomp[adaptation == "0%" & rcp == "RCP 7.0" & component != "Total"]

	fig3b <- ggplot(decomp_time, aes(x = factor(year), y = delta_sd, fill = component)) +
		geom_col(position = "stack", width = 0.65) +
		geom_hline(yintercept = 0, colour = "grey20", linewidth = 0.4) +
		facet_wrap(~ city_name, ncol = 4) +
		scale_fill_manual(
			"Temperature\ncategory",
			values = c(
				"Cold"               = COL_COLD,
				"Moderate heat\n(MMT–97.5p)" = COL_MODHEAT,
				"Extreme heat\n(>97.5p)"     = COL_EXHEAT
			)
		) +
		labs(
			title = "ΔSD Decomposition Over Time — RCP 7.0, No Adaptation",
			subtitle = "Heat categories grow over time as temperatures increase.",
			x = "Year", y = "ΔSD (years)"
		) +
		theme_bw(base_size = 10) +
		theme(
			strip.background = element_rect(fill = "grey95"),
			panel.grid.minor = element_blank(),
			legend.position  = "right"
		)

	fig3 <- fig3a / fig3b + plot_layout(heights = c(1, 1.5)) +
		plot_annotation(tag_levels = "A")

	save_plot(fig3, "li_temperature_decomposition", width = 14, height = 11)

	# Also: e-dagger decomposition for cross-check
	fig3c <- ggplot(decomp_sub, aes(x = city_name, y = delta_edagger, fill = component)) +
		geom_col(position = "stack", width = 0.7) +
		geom_hline(yintercept = 0, colour = "grey20", linewidth = 0.4) +
		facet_wrap(~ rcp, ncol = 3) +
		scale_fill_manual(
			"Temperature\ncategory",
			values = c(
				"Cold"               = COL_COLD,
				"Moderate heat\n(MMT–97.5p)" = COL_MODHEAT,
				"Extreme heat\n(>97.5p)"     = COL_EXHEAT
			)
		) +
		labs(
			title = "Decomposition of Δe† (e-dagger) by Temperature Category (2075)",
			subtitle = "e-dagger = average years of life lost at death. Positive = more years lost.",
			x = NULL, y = "Δe† (years)"
		) +
		theme_bw(base_size = 10) +
		theme(
			axis.text.x      = element_text(angle = 30, hjust = 1),
			strip.background = element_rect(fill = "grey95"),
			panel.grid.minor = element_blank(),
			legend.position  = "right"
		)

	save_plot(fig3c, "li_edagger_decomposition", width = 12, height = 6)

} else {
	cat("  [SKIP] No decomposition data. Requires component multipliers.\n")
	cat("         Rerun: Rscript pipeline/run_cities.R to generate components.\n")
}

cat("\nLifespan inequality plots complete.\n")
