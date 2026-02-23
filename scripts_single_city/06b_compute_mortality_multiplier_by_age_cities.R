################################################################################
#
# Mortality Multiplier by Age for Different Cities (Year 2075) + Decomposition
#
# This script computes the mortality multiplier for single-year ages (20-100)
# interpolated from age-group RR curves, for the year 2075, for three cities:
# Helsinki, Bucharest, and Rome.
#
# It produces:
#  1) A 3-panel figure (one per city) showing the TOTAL multiplier in 2075
#  2) A 3-panel figure (one per city) showing HEAT / COLD / TOTAL in 2075
#
# Styling follows Script 1 closely.
#
################################################################################

library(data.table)
library(arrow)
library(dplyr)
library(dlnm)
library(splines)
library(ggplot2)
library(showtext)

#------------------------------------------------------------------------------
# IE Blue Template Styling (match Script 1)
#------------------------------------------------------------------------------

font_add("Montserrat",
         regular    = "fonts/Montserrat-Regular.ttf",
         bold       = "fonts/Montserrat-Bold.ttf",
         italic     = "fonts/Montserrat-Italic.ttf",
         bolditalic = "fonts/Montserrat-BoldItalic.ttf")
showtext_auto()

OceanBlue    <- "#000066"
ElectricBlue <- "#0000db"
SeaBlue      <- "#47bfff"
TechGreen    <- "#6DC201"
WarmRed      <- "#D7263D"
CoolBlue     <- "#1B98E0"
NeutralGrey  <- "#7F7F7F"

BASE_SIZE <- 20

theme_ie <- function(base_size = NULL) {
  base_size <- if (exists("plot_base_size")) plot_base_size else if (!is.null(base_size)) base_size else 12
  theme_minimal(base_size = base_size, base_family = "Montserrat") +
    theme(
      text = element_text(family = "Montserrat", color = OceanBlue),
      plot.title = element_text(face = "bold", color = OceanBlue, size = base_size * 1.4),
      plot.subtitle = element_text(color = OceanBlue, size = base_size * 0.9),
      plot.caption = element_text(hjust = 0, size = base_size * 0.75, color = OceanBlue),
      axis.title = element_text(color = OceanBlue, face = "bold"),
      axis.text = element_text(color = OceanBlue),
      legend.title = element_text(color = OceanBlue, face = "bold"),
      legend.text = element_text(color = OceanBlue),
      panel.grid.major = element_line(color = "#e0e0e0"),
      panel.grid.minor = element_blank(),
      legend.position = "bottom"
    )
}

#------------------------------------------------------------------------------
# Load configuration (same as Script 1)
#------------------------------------------------------------------------------
source("config.R")

#------------------------------------------------------------------------------
# Cities to compare (codes must match data/coefs.csv and tmeanproj.gz.parquet)
#------------------------------------------------------------------------------
cities <- list(
  list(name = "Helsinki",  code = "FI001C"),
  list(name = "Bucharest", code = "RO001C"),
  list(name = "Rome",      code = "IT001C")
)

# Target year for comparison
plot_year <- 2075

# Single-year age range
age_range <- 20:100

# Scenario: SSP3 (RCP 7.0)
target_ssp <- "3"
ssp_to_rcp <- list(
  "1" = "2.6",
  "2" = "4.5",
  "3" = "7.0",
  "5" = "8.5"
)
target_rcp <- ssp_to_rcp[[target_ssp]]

# Multiplier range for plotting (match Script 1)
multiplier_ylim <- c(0.96, 1.22)

#------------------------------------------------------------------------------
# Function: compute mortality multiplier by age for one city + decomposition
#------------------------------------------------------------------------------
compute_city_multiplier_decomp <- function(city_name, city_code) {

  cat(sprintf("\n--- City: %s (%s) ---\n", city_name, city_code))

  #--------------------------------------------------------------------------
  # Load projected temperature data (city)
  #--------------------------------------------------------------------------
  cat("Loading projected temperature data...\n")

  proj_data <- open_dataset("data/tmeanproj.gz.parquet") %>%
    filter(URAU_CODE == city_code) %>%
    collect() %>%
    as.data.table()

  proj_data[, year := year(date)]

  gcm_cols <- names(proj_data)[grepl("^tas_", names(proj_data))]
  gcm_cols <- gcm_cols[!gsub("tas_", "", gcm_cols) %in% gcmexcl]

  cat(sprintf("Using %d GCMs\n", length(gcm_cols)))

  #--------------------------------------------------------------------------
  # Load RR coefficients
  #--------------------------------------------------------------------------
  cat("Loading RR coefficients...\n")

  coefs_all <- fread("data/coefs.csv")
  coefs_city <- coefs_all[URAU_CODE == city_code]

  if (nrow(coefs_city) == 0) {
    stop(sprintf("No coefficients found for %s (%s) in data/coefs.csv.", city_name, city_code))
  }

  #--------------------------------------------------------------------------
  # Define basis function parameters using historical data
  #--------------------------------------------------------------------------
  cat("Defining basis function parameters...\n")

  hist_data <- proj_data[ssp == "hist"]
  hist_temps <- unlist(hist_data[, ..gcm_cols], use.names = FALSE)
  hist_temps <- hist_temps[!is.na(hist_temps)]

  if (length(hist_temps) == 0 || any(!is.finite(hist_temps))) {
    stop(sprintf("No valid historical temperature data for city %s (%s).", city_name, city_code))
  }

  varknots <- quantile(hist_temps, varper / 100, na.rm = TRUE)
  varbound <- range(hist_temps, na.rm = TRUE)

  if (any(!is.finite(varbound))) {
    stop(sprintf("Invalid temperature range for city %s (%s): %s",
                 city_name, city_code, paste(varbound, collapse = ", ")))
  }

  argvar <- list(fun = varfun, degree = vardegree, knots = varknots, Bound = varbound)

  cat(sprintf("Historical temperature range: %.1f°C to %.1f°C\n", varbound[1], varbound[2]))

  #--------------------------------------------------------------------------
  # Compute RR curves by age group and find MMT (match Script 1)
  #--------------------------------------------------------------------------
  cat("Computing RR curves for each age group...\n")

  temp_seq <- seq(varbound[1], varbound[2], by = 0.5)
  n_temp <- length(temp_seq)

  basis <- do.call(onebasis, c(list(x = temp_seq), argvar))

  rr_matrix <- matrix(NA, nrow = n_temp, ncol = length(agelabs))
  mmt_vec <- numeric(length(agelabs))

  for (i in seq_along(agelabs)) {
    age <- agelabs[i]

    coef_row <- coefs_city[agegroup == age]
    if (nrow(coef_row) == 0) {
      stop(sprintf("Missing coefficients for age group %s in %s (%s).", age, city_name, city_code))
    }

    coefs <- as.numeric(coef_row[, .(b1, b2, b3, b4, b5)])
    if (any(!is.finite(coefs))) {
      stop(sprintf("Non-finite coefficients for age group %s in %s (%s).", age, city_name, city_code))
    }

    log_rr <- basis %*% coefs

    # Find MMT in 25-99 percentile range
    ind <- temp_seq >= quantile(temp_seq, 0.25) & temp_seq <= quantile(temp_seq, 0.99)
    mmt <- temp_seq[ind][which.min(log_rr[ind])]
    mmt_vec[i] <- mmt

    # Center at MMT
    cenvec <- do.call(onebasis, c(list(x = mmt), argvar))
    log_rr_centered <- log_rr - drop(cenvec %*% coefs)

    # Force RR >= 1
    rr <- pmax(exp(log_rr_centered), 1)
    rr_matrix[, i] <- as.vector(rr)
  }

  #--------------------------------------------------------------------------
  # Interpolate RR to single-year ages (20-100)
  #--------------------------------------------------------------------------
  cat("Interpolating RR to single-year ages...\n")

  rr_single_age <- matrix(NA, nrow = n_temp, ncol = length(age_range))
  colnames(rr_single_age) <- age_range

  for (t_idx in seq_len(n_temp)) {
    rr_at_temp <- rr_matrix[t_idx, ]
    rr_interp <- approx(x = age_midpoints, y = rr_at_temp,
                        xout = age_range, rule = 2)$y
    rr_single_age[t_idx, ] <- rr_interp
  }

  # Interpolate MMT to single-year ages (needed for heat/cold split)
  mmt_single_age <- approx(x = age_midpoints, y = mmt_vec,
                           xout = age_range, rule = 2)$y

  #--------------------------------------------------------------------------
  # Helper: average RR by age over a temperature vector, with component split
  #--------------------------------------------------------------------------
  compute_avg_rr_by_age_component <- function(temps, component = c("total", "heat", "cold")) {
    component <- match.arg(component)
    temps <- temps[!is.na(temps)]
    if (length(temps) == 0) return(rep(NA_real_, length(age_range)))

    temp_indices <- sapply(temps, function(t) which.min(abs(temp_seq - t)))
    rr_vals <- rr_single_age[temp_indices, , drop = FALSE]

    # Heat/cold decomposition logic (match Script 1)
    if (component != "total") {
      for (j in seq_along(age_range)) {
        mmt <- mmt_single_age[j]
        if (component == "heat") {
          rr_vals[temps <= mmt, j] <- 1
        } else if (component == "cold") {
          rr_vals[temps > mmt, j] <- 1
        }
      }
    }

    colMeans(rr_vals)
  }

  #--------------------------------------------------------------------------
  # Pool daily GCM temperatures over the baseline period (match Script 1)
  #--------------------------------------------------------------------------
  cat(sprintf("Computing baseline RR (%s) by age...\n", baseline_temp_label))

  baseline_hist <- proj_data[ssp == "hist" & year %in% baseline_temp_period]
  baseline_proj <- proj_data[ssp %in% ssp_codes & year %in% baseline_temp_period & year > 2014]

  baseline_temps_all <- c(
    unlist(baseline_hist[, ..gcm_cols], use.names = FALSE),
    unlist(baseline_proj[, ..gcm_cols], use.names = FALSE)
  )
  baseline_temps_all <- baseline_temps_all[!is.na(baseline_temps_all)]

  #--------------------------------------------------------------------------
  # Projected temps for plot_year (averaging across GCMs, match Script 1)
  #--------------------------------------------------------------------------
  cat(sprintf("Computing projected RR by age for year %d...\n", plot_year))

  year_data <- proj_data[ssp == target_ssp & year == plot_year]
  year_temps_all <- c()
  for (gcm_col in gcm_cols) year_temps_all <- c(year_temps_all, year_data[[gcm_col]])
  year_temps_all <- year_temps_all[!is.na(year_temps_all)]

  #--------------------------------------------------------------------------
  # Compute multipliers for each component: total/heat/cold
  #--------------------------------------------------------------------------
  cat("Computing multipliers: total / heat / cold...\n")

  comp_codes <- c("total", "heat", "cold")
  comp_labels <- c(total = "Total", heat = "Heat", cold = "Cold")

  out_list <- list()

  for (comp in comp_codes) {

    rr_baseline <- compute_avg_rr_by_age_component(baseline_temps_all, component = comp)
    rr_future   <- compute_avg_rr_by_age_component(year_temps_all,     component = comp)

    multiplier <- rr_future / rr_baseline

    out_list[[comp]] <- data.table(
      city = city_name,
      city_code = city_code,
      year = plot_year,
      age = age_range,
      component = comp_labels[[comp]],
      avg_rr = rr_future,
      multiplier = multiplier
    )
  }

  out <- rbindlist(out_list)
  return(out)
}

#------------------------------------------------------------------------------
# Compute multipliers for all cities (total/heat/cold)
#------------------------------------------------------------------------------
cat("Computing multipliers for all cities...\n")

results_list <- list()
for (ct in cities) {
  results_list[[ct$name]] <- compute_city_multiplier_decomp(ct$name, ct$code)
}
results_decomp <- rbindlist(results_list)

# Convenience: total-only subset
results_total <- results_decomp[component == "Total"]

cat("\nMultiplier Summary by City (Total):\n")
print(results_total[, .(
  min_mult = min(multiplier, na.rm = TRUE),
  max_mult = max(multiplier, na.rm = TRUE),
  mult_at_65 = multiplier[age == 65][1]
), by = city])

#------------------------------------------------------------------------------
# Save results
#------------------------------------------------------------------------------
cat("\nSaving results...\n")
fwrite(results_decomp, sprintf("results_csv/mortality_multiplier_by_age_cities_%d_decomp.csv", plot_year))

#------------------------------------------------------------------------------
# FIGURE 1: TOTAL multiplier — 3 panels (one per city), Script 1 style
#------------------------------------------------------------------------------
cat("\nCreating visualization (TOTAL)...\n")

p_total <- ggplot(results_total, aes(x = age, y = multiplier)) +
  geom_hline(yintercept = 1, linetype = "dashed", color = OceanBlue, alpha = 0.5) +
  geom_line(linewidth = 0.7, color = OceanBlue) +
  facet_wrap(~ city, ncol = 3) +
  scale_x_continuous(breaks = seq(20, 100, by = 10)) +
  scale_y_continuous(limits = multiplier_ylim, labels = scales::number_format(accuracy = 0.01)) +
  labs(
    x = "Age",
    y = "Mortality Multiplier",
    title = sprintf("Mortality Multiplier by Age (%d)", plot_year),
    subtitle = sprintf("Under RCP %s, relative to 2023 baseline", target_rcp)
  ) +
  theme_ie(base_size = BASE_SIZE) +
  theme(
    legend.position = "none",
    legend.margin = margin(t = -5),
    strip.text = element_text(face = "bold", color = OceanBlue, size = BASE_SIZE),
    plot.margin = margin(10, 15, 10, 10)
  )

png_file <- file.path(dir_img, sprintf("multi_cities_%d_total.png", plot_year))
ggsave(png_file, p_total, width = 9, height = 4, dpi = 300, bg = "white")

pdf_file <- file.path(dir_img, sprintf("multi_cities_%d_total.pdf", plot_year))
ggsave(pdf_file, p_total, width = 9, height = 4, device = cairo_pdf)

jpg_file <- file.path(dir_img, sprintf("multi_cities_%d_total.jpg", plot_year))
ggsave(jpg_file, p_total, width = 9, height = 4, dpi = 300, bg = "white")

cat(sprintf("TOTAL plot saved to %s\n", pdf_file))

#------------------------------------------------------------------------------
# FIGURE 2: Decomposition (Heat / Cold / Total) — 3 panels (one per city)
#------------------------------------------------------------------------------
cat("\nCreating visualization (DECOMPOSITION)...\n")

component_colors <- c(
  "Heat"  = WarmRed,
  "Total" = NeutralGrey,
  "Cold"  = CoolBlue
)

p_decomp <- ggplot(results_decomp, aes(x = age, y = multiplier, color = component)) +
  geom_hline(yintercept = 1, linetype = "dashed", color = OceanBlue, alpha = 0.4) +
  geom_line(linewidth = 0.8) +
  facet_wrap(~ city, ncol = 3) +
  scale_color_manual(values = component_colors, name = NULL) +
  scale_x_continuous(breaks = seq(20, 100, by = 10)) +
  scale_y_continuous(limits = multiplier_ylim, labels = scales::number_format(accuracy = 0.01)) +
  labs(
    x = "Age",
    y = "Mortality Multiplier",
    title = sprintf("Mortality Multiplier Decomposition by Age (%d)", plot_year),
    subtitle = sprintf("Under RCP %s, relative to %s baseline", target_rcp, baseline_temp_label)
  ) +
  theme_ie(base_size = BASE_SIZE) +
  theme(
    legend.position = "bottom",
    legend.margin = margin(t = -5),
    strip.text = element_text(face = "bold", color = OceanBlue, size = BASE_SIZE),
    plot.margin = margin(10, 15, 10, 10)
  )

png_file2 <- file.path(dir_img, sprintf("multi_cities_%d_decomposition.png", plot_year))
ggsave(png_file2, p_decomp, width = 9, height = 4, dpi = 300, bg = "white")

pdf_file2 <- file.path(dir_img, sprintf("multi_cities_%d_decomposition.pdf", plot_year))
ggsave(pdf_file2, p_decomp, width = 9, height = 4, device = cairo_pdf)

jpg_file2 <- file.path(dir_img, sprintf("multi_cities_%d_decomposition.jpg", plot_year))
ggsave(jpg_file2, p_decomp, width = 9, height = 4, dpi = 300, bg = "white")

cat(sprintf("DECOMPOSITION plot saved to %s\n", pdf_file2))

cat("\nDone!\n")