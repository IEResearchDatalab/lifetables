################################################################################
#
# Lifespan Inequality Functions
#
# Implements demographic measures of lifespan inequality (LI) following
# Aburto et al. (2022) "Quantifying impacts of COVID-19 on lifespan inequality"
# and standard lifetable demography.
#
# Core metrics:
#   - e(x)     : life expectancy (remaining lifetime) at age x
#   - SD(x)    : standard deviation of age at death, conditional on age x
#   - e†(x)    : e-dagger, average years of life lost at death (Vaupel 2011)
#   - H(x)     : Keyfitz H (entropy of survival curve) = e†(x) / e(x)
#
# Key insight (from notes): a mortality change at age a contributes POSITIVELY
# to LI (increases SD) if a < e(x), and NEGATIVELY (decreases SD) if a > e(x).
# This is why climate-driven mortality in older ages may REDUCE inequality.
#
# All functions operate on life table columns; they are designed to work with
# the cohort life tables produced by R/cohort_lifetable.R, which cover ages 20-100
# for a single birth cohort.
#
################################################################################

#' Compute life table columns Lx, Tx, ex from dx and lx
#'
#' @param ages Integer vector of ages
#' @param lx  Numeric vector of survivorship (radix = 100000)
#' @param dx  Numeric vector of deaths at each age
#' @param ax  Numeric vector of fraction of year lived in age interval (default 0.5)
#' @return data.table with columns: age, lx, dx, Lx, Tx, ex
compute_lt_columns <- function(ages, lx, dx, ax = NULL) {
	n <- length(ages)
	if (is.null(ax)) ax <- rep(0.5, n)

	# Person-years lived (Lx): standard Chiang formula
	# For last age (open interval), assume L_omega = l_omega * ax_omega
	Lx <- numeric(n)
	for (i in 1:(n - 1)) {
		Lx[i] <- lx[i + 1] + ax[i] * dx[i]
	}
	Lx[n] <- lx[n] * ax[n]  # terminal age

	# Total person-years above age x
	Tx <- rev(cumsum(rev(Lx)))

	# Remaining life expectancy
	ex <- ifelse(lx > 0, Tx / lx, 0)

	data.table::data.table(
		age = ages,
		lx  = lx,
		dx  = dx,
		Lx  = Lx,
		Tx  = Tx,
		ex  = ex
	)
}

#' Compute lifespan inequality metrics from a life table
#'
#' Computes the following LI metrics conditional on the starting age of the
#' cohort (age 20 in the standard pipeline):
#'   - e0    : life expectancy (remaining years from start age)
#'   - mean_age : mean age at death
#'   - sd    : standard deviation of age at death (primary LI metric)
#'   - var   : variance of age at death
#'   - edagger : e-dagger = expected years of life lost (Vaupel entropy)
#'   - H     : Keyfitz H = edagger / e0 (scale-free LI)
#'   - cv    : coefficient of variation (sd / mean_age)
#'
#' @param ages  Integer vector of ages
#' @param lx    Numeric vector of survivorship
#' @param dx    Numeric vector of deaths
#' @param ax    Numeric vector of ax (default 0.5)
#' @return Named numeric vector of LI metrics
compute_li_metrics <- function(ages, lx, dx, ax = NULL) {
	n <- length(ages)
	if (is.null(ax)) ax <- rep(0.5, n)

	radix <- lx[1]
	if (radix == 0) return(rep(NA_real_, 7))

	# Compute full life table
	lt <- compute_lt_columns(ages, lx, dx, ax)

	# Life expectancy at start age (remaining years)
	e0 <- lt$Tx[1] / lt$lx[1]

	# Mean age at death: Σ (x + ax) * dx / l0
	# (ages at mid-interval)
	age_mid <- ages + ax
	mean_age <- sum(age_mid * dx) / radix

	# Variance and SD of age at death
	var_age <- sum((age_mid - mean_age)^2 * dx) / radix
	sd_age  <- sqrt(var_age)

	# e-dagger: average remaining life expectancy at age of death
	# e†(start) = Σ dx * ex / l0
	edagger <- sum(dx * lt$ex) / radix

	# Keyfitz H entropy
	H <- ifelse(e0 > 0, edagger / e0, NA_real_)

	# Coefficient of variation
	cv <- ifelse(mean_age > 0, sd_age / mean_age, NA_real_)

	c(
		e0       = e0,
		mean_age = mean_age,
		sd       = sd_age,
		var      = var_age,
		edagger  = edagger,
		H        = H,
		cv       = cv
	)
}

#' Compute LI metrics for both base and climate-adjusted life tables
#'
#' @param lt_dt  data.table from build_cohort_lifetable() with columns:
#'               age, lx_base, lx_clim, dx_base, dx_clim, ax (optional)
#' @return Named list with elements: base, clim, delta (all named numeric vectors)
compute_li_pair <- function(lt_dt) {
	ax_vec <- if ("ax" %in% names(lt_dt)) lt_dt$ax else rep(0.5, nrow(lt_dt))

	base <- compute_li_metrics(lt_dt$age, lt_dt$lx_base, lt_dt$dx_base, ax_vec)
	clim <- compute_li_metrics(lt_dt$age, lt_dt$lx_clim, lt_dt$dx_clim, ax_vec)

	delta <- clim - base

	list(base = base, clim = clim, delta = delta)
}

#' Compute LI decomposition: attribution to each temperature category
#'
#' Given component multipliers (extreme_heat, moderate_heat, cold), compute
#' separate climate-adjusted dx for each category and return per-category LI delta.
#'
#' @param lt_dt    data.table with age, lx_base, dx_base, mx_base, ax
#' @param comp_dt  data.table with columns: component, age, year, multiplier
#'                 where component ∈ {extreme_heat, moderate_heat, cold, total}
#' @return data.table with one row per component, columns: component, delta_sd, delta_edagger, delta_e0
compute_li_decomposition <- function(lt_dt, comp_dt) {

	# For each component, rebuild dx using that component's multiplier
	components <- unique(comp_dt$component)
	result_rows <- list()

	for (comp in components) {
		comp_mults <- comp_dt[component == comp, .(age, multiplier)]

		# Merge multipliers into life table
		lt_comp <- merge(lt_dt[, .(age, lx_base, dx_base, mx_base,
		                           ax = if ("ax" %in% names(lt_dt)) ax else 0.5)],
		                 comp_mults, by = "age", all.x = TRUE)
		lt_comp[is.na(multiplier), multiplier := 1]

		# Compute climate-adjusted qx and survivorship for this component only
		lt_comp[, mx_comp := mx_base * multiplier]
		lt_comp[, qx_comp := 1 - exp(-mx_comp)]  # continuous-time approximation
		lt_comp[qx_comp > 1, qx_comp := 1]

		# Rebuild lx and dx
		n <- nrow(lt_comp)
		lx_c <- numeric(n)
		lx_c[1] <- lt_comp$lx_base[1]
		for (i in 2:n) lx_c[i] <- lx_c[i - 1] * (1 - lt_comp$qx_comp[i - 1])
		dx_c <- lx_c * lt_comp$qx_comp

		ax_c <- if ("ax" %in% names(lt_comp)) lt_comp$ax else rep(0.5, n)
		li_c <- compute_li_metrics(lt_comp$age, lx_c, dx_c, ax_c)
		li_b <- compute_li_metrics(lt_comp$age, lt_comp$lx_base, lt_comp$dx_base, ax_c)

		result_rows[[comp]] <- data.table::data.table(
			component     = comp,
			delta_e0      = li_c["e0"] - li_b["e0"],
			delta_sd      = li_c["sd"] - li_b["sd"],
			delta_edagger = li_c["edagger"] - li_b["edagger"],
			delta_H       = li_c["H"] - li_b["H"]
		)
	}

	data.table::rbindlist(result_rows)
}

#' Compute the age-specific sensitivity of SD to mortality changes
#'
#' Based on Keyfitz (1977) / Shkolnikov et al. (2003):
#' dSD/dmu(x) is proportional to (x - mean_age) * lx
#' → positive if x < mean_age  (increases inequality)
#' → negative if x > mean_age  (decreases inequality)
#'
#' @param lt_dt data.table with age, lx_base, dx_base, ax (optional)
#' @return data.table with age, sensitivity_sd (sign indicates direction)
compute_sd_sensitivity <- function(lt_dt) {
	ax_vec <- if ("ax" %in% names(lt_dt)) lt_dt$ax else rep(0.5, nrow(lt_dt))
	li     <- compute_li_metrics(lt_dt$age, lt_dt$lx_base, lt_dt$dx_base, ax_vec)
	mean_age <- li["mean_age"]

	age_mid    <- lt_dt$age + ax_vec
	sensitivity <- (age_mid - mean_age) * lt_dt$lx_base / lt_dt$lx_base[1]

	data.table::data.table(
		age         = lt_dt$age,
		sensitivity = sensitivity,
		mean_age    = mean_age
	)
}

#' Aggregate LI metrics across all scenarios for a single city
#'
#' @param lt_all  data.table with all cohort life tables (stacked), containing:
#'                columns: rcp, adaptation, age, lx_base, lx_clim, dx_base, dx_clim
#' @return data.table with one row per scenario (rcp × adaptation), LI metrics
compute_li_all_scenarios <- function(lt_all) {

	scenarios <- unique(lt_all[, .(rcp, adaptation)])
	result_list <- list()

	for (i in seq_len(nrow(scenarios))) {
		rcp_val  <- scenarios$rcp[i]
		adapt_val <- scenarios$adaptation[i]

		lt_sub <- lt_all[rcp == rcp_val & adaptation == adapt_val]
		lt_sub <- lt_sub[order(age)]

		if (nrow(lt_sub) == 0) next

		li_pair <- compute_li_pair(lt_sub)

		result_list[[i]] <- data.table::data.table(
			rcp        = rcp_val,
			adaptation = adapt_val,
			# Base metrics
			e0_base       = li_pair$base["e0"],
			sd_base       = li_pair$base["sd"],
			edagger_base  = li_pair$base["edagger"],
			H_base        = li_pair$base["H"],
			# Climate metrics
			e0_clim       = li_pair$clim["e0"],
			sd_clim       = li_pair$clim["sd"],
			edagger_clim  = li_pair$clim["edagger"],
			H_clim        = li_pair$clim["H"],
			# Deltas
			delta_e0      = li_pair$delta["e0"],
			delta_sd      = li_pair$delta["sd"],
			delta_edagger = li_pair$delta["edagger"],
			delta_H       = li_pair$delta["H"]
		)
	}

	data.table::rbindlist(result_list)
}
