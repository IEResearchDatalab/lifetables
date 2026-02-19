################################################################################
#
# Mortality Multiplier by Age for Different Years
# 
# This script computes the mortality multiplier for single-year ages (20-100)
# interpolated from age-group RR curves, for years 2050, 2075, and 2099.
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
# IE Blue Template Styling
#------------------------------------------------------------------------------

font_add("Montserrat", 
         regular = "fonts/Montserrat-Regular.ttf",
         bold = "fonts/Montserrat-Bold.ttf",
         italic = "fonts/Montserrat-Italic.ttf",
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
# Load city configuration
#------------------------------------------------------------------------------
source("config.R")

# Target years for comparison
target_years <- c(2050, 2075, 2099)

# Single-year age range
age_range <- 20:100

# Use RCP 7.0 for this visualization (high scenario)
target_ssp <- "3"
# Dictionary to map SSP to RCP for file filtering
ssp_to_rcp <- list(
  "1" = "2.6",
  "2" = "4.5",
  "3" = "7.0",
  "5" = "8.5"
)
target_rcp <- ssp_to_rcp[[target_ssp]]

# Mortality multiplier range for plotting
multiplier_ylim <- c(0.96, 1.22)

#------------------------------------------------------------------------------
# Step 1: Load 2023 ERA5 temperature data for city (baseline)
#------------------------------------------------------------------------------

cat("Loading 2023 ERA5 temperature data...\n")

nc_files <- list.files("data/2023_temp", pattern = paste0(city_name_lower, "_2023_\\d{2}\\.nc$"),
                       full.names = TRUE)
nc_files <- sort(nc_files)

if (length(nc_files) == 0) {
  warning(sprintf("No 2023 ERA5 NetCDFs found for %s in data/2023_temp/. Attempting to download using download_era5_2023.py (requires CDS API credentials in ~/.cdsapirc).", city_name))

  # Try to invoke the Python downloader automatically once
  py <- Sys.which("python")
  if (py == "") py <- Sys.which("python3")
  if (py == "") {
    stop("Python executable not found in PATH. Please run download_era5_2023.py manually to fetch NetCDFs.")
  }

  downloader <- file.path(getwd(), "download_era5_2023.py")
  if (!file.exists(downloader)) {
    stop(sprintf("Downloader script not found at %s. Please run download_era5_2023.py manually.", downloader))
  }

  message(sprintf("Running: %s --city %s --outdir data/2023_temp", downloader, city_name_lower))
  status <- system2(py, args = c(downloader, "--city", city_name_lower, "--outdir", "data/2023_temp"), stdout = "", stderr = "")
  if (status != 0) {
    stop("Automatic ERA5 download failed (non-zero exit). Please run download_era5_2023.py manually and ensure CDS credentials are configured.")
  }

  # Re-scan for NetCDFs
  nc_files <- list.files("data/2023_temp", pattern = paste0(city_name_lower, "_2023_\\d{2}\\.nc$"),
                         full.names = TRUE)
  nc_files <- sort(nc_files)
  if (length(nc_files) == 0) {
    stop(sprintf("Downloader finished but no 2023 ERA5 NetCDFs found for %s in data/2023_temp/.", city_name))
  }
}

temp_2023_list <- lapply(nc_files, function(f) {
  r <- terra::rast(f)
  vals <- terra::global(r, "mean", na.rm = TRUE)$mean
  vals_celsius <- vals - 273.15
  month <- as.numeric(gsub(".*_(\\d{2})\\.nc$", "\\1", f))
  n_days <- terra::nlyr(r)
  start_date <- as.Date(paste0("2023-", sprintf("%02d", month), "-01"))
  dates <- seq(start_date, by = "day", length.out = n_days)
  data.table(date = dates, tmean_2023 = vals_celsius)
})

temp_2023 <- rbindlist(temp_2023_list)
temp_2023 <- temp_2023[order(date)]

cat(sprintf("Loaded %d days of 2023 temperature data\n", nrow(temp_2023)))

#------------------------------------------------------------------------------
# Step 2: Load projected temperature data
#------------------------------------------------------------------------------

cat("\nLoading projected temperature data...\n")

proj_data <- open_dataset("data/tmeanproj.gz.parquet") %>%
  filter(URAU_CODE == city_code) %>%
  collect() %>%
  as.data.table()

proj_data[, year := year(date)]

gcm_cols <- names(proj_data)[grepl("^tas_", names(proj_data))]
gcm_cols <- gcm_cols[!gsub("tas_", "", gcm_cols) %in% gcmexcl]

cat(sprintf("Using %d GCMs\n", length(gcm_cols)))

#------------------------------------------------------------------------------
# Step 2: Load RR coefficients for all age groups
#------------------------------------------------------------------------------

cat("\nLoading RR coefficients...\n")

coefs_all <- fread("data/coefs.csv")
coefs_city <- coefs_all[URAU_CODE == city_code]

cat(sprintf("Loaded coefficients for %d age groups\n", nrow(coefs_city)))

#------------------------------------------------------------------------------
# Step 3: Define basis function parameters using historical data
#------------------------------------------------------------------------------

cat("\nDefining basis function parameters...\n")

hist_data <- proj_data[ssp == "hist"]
hist_temps <- unlist(hist_data[, ..gcm_cols], use.names = FALSE)
hist_temps <- hist_temps[!is.na(hist_temps)]

varknots <- quantile(hist_temps, varper / 100, na.rm = TRUE)
varbound <- range(hist_temps, na.rm = TRUE)

argvar <- list(fun = varfun, degree = vardegree, knots = varknots, Bound = varbound)

cat(sprintf("Historical temperature range: %.1f°C to %.1f°C\n", varbound[1], varbound[2]))

#------------------------------------------------------------------------------
# Step 4: Compute RR curves for each age group and find MMT
#------------------------------------------------------------------------------

cat("\nComputing RR curves for each age group...\n")

# Temperature sequence
temp_seq <- seq(varbound[1], varbound[2], by = 0.5)
n_temp <- length(temp_seq)

# Build basis
basis <- do.call(onebasis, c(list(x = temp_seq), argvar))

# Store RR matrix: rows = temperature, columns = age groups
rr_matrix <- matrix(NA, nrow = n_temp, ncol = length(agelabs))
mmt_vec <- numeric(length(agelabs))

for (i in seq_along(agelabs)) {
  age <- agelabs[i]
  coef_row <- coefs_city[agegroup == age]
  coefs <- as.numeric(coef_row[, .(b1, b2, b3, b4, b5)])
  
  log_rr <- basis %*% coefs
  
  # Find MMT in 25-99 percentile range
  ind <- temp_seq >= quantile(temp_seq, 0.25) & temp_seq <= quantile(temp_seq, 0.99)
  mmt <- temp_seq[ind][which.min(log_rr[ind])]
  mmt_vec[i] <- mmt
  
  # Center at MMT
  cenvec <- do.call(onebasis, c(list(x = mmt), argvar))
  log_rr_centered <- log_rr - drop(cenvec %*% coefs)
  
  rr <- pmax(exp(log_rr_centered), 1)
  rr_matrix[, i] <- as.vector(rr)
  
  cat(sprintf("  %s (midpoint: %.1f): MMT = %.1f°C\n", age, age_midpoints[i], mmt))
}

#------------------------------------------------------------------------------
# Step 5: Interpolate RR to single-year ages
#------------------------------------------------------------------------------

cat("\nInterpolating RR to single-year ages...\n")

# For each temperature, interpolate RR across ages
rr_single_age <- matrix(NA, nrow = n_temp, ncol = length(age_range))
colnames(rr_single_age) <- age_range

for (t_idx in seq_len(n_temp)) {
  rr_at_temp <- rr_matrix[t_idx, ]
  # Linear interpolation with extrapolation at boundaries
  rr_interp <- approx(x = age_midpoints, y = rr_at_temp, 
                      xout = age_range, rule = 2)$y
  rr_single_age[t_idx, ] <- rr_interp
}

# Also interpolate MMT for each single-year age
mmt_single_age <- approx(x = age_midpoints, y = mmt_vec, 
                         xout = age_range, rule = 2)$y

cat(sprintf("Interpolated to %d single-year ages (20-100)\n", length(age_range)))

#------------------------------------------------------------------------------
# Step 6: Function to compute average RR for a temperature vector at each age
#------------------------------------------------------------------------------

compute_avg_rr_by_age <- function(temps) {
  temps <- temps[!is.na(temps)]
  if (length(temps) == 0) return(rep(NA_real_, length(age_range)))
  
  # For each temperature in the vector, find the closest index in temp_seq
  temp_indices <- sapply(temps, function(t) {
    which.min(abs(temp_seq - t))
  })
  
  # Get RR matrix for these temperature indices
  rr_vals <- rr_single_age[temp_indices, , drop = FALSE]
  
  # Apply component filtering per age (heat/cold decomposition)
  if (rr_component != "total") {
    for (j in seq_along(age_range)) {
      mmt <- mmt_single_age[j]
      if (rr_component == "heat") {
        rr_vals[temps <= mmt, j] <- 1
      } else if (rr_component == "cold") {
        rr_vals[temps > mmt, j] <- 1
      }
    }
  }
  
  # Average RR across all days for each age
  avg_rr <- colMeans(rr_vals)
  return(avg_rr)
}

#------------------------------------------------------------------------------
# Step 7: Compute average RR for baseline period (by age)
#------------------------------------------------------------------------------

cat(sprintf("\nComputing baseline RR (%s) by age...\n", baseline_temp_label))
cat(sprintf("  RR component: %s\n", rr_component))

# Pool daily GCM temperatures over the baseline period
baseline_hist <- proj_data[ssp == "hist" & year %in% baseline_temp_period]
baseline_proj <- proj_data[ssp %in% ssp_codes & year %in% baseline_temp_period & year > 2014]

baseline_temps_all <- c(
  unlist(baseline_hist[, ..gcm_cols], use.names = FALSE),
  unlist(baseline_proj[, ..gcm_cols], use.names = FALSE)
)
baseline_temps_all <- baseline_temps_all[!is.na(baseline_temps_all)]

rr_baseline_by_age <- compute_avg_rr_by_age(baseline_temps_all)

cat(sprintf("Baseline RR range: %.4f to %.4f\n", min(rr_baseline_by_age), max(rr_baseline_by_age)))

#------------------------------------------------------------------------------
# Step 8: Compute average RR for target years (averaging across GCMs)
#------------------------------------------------------------------------------

cat("\nComputing projected RR by age for target years...\n")

results_list <- list()

for (yr in target_years) {
  cat(sprintf("  Processing year %d...\n", yr))
  
  year_data <- proj_data[ssp == target_ssp & year == yr]
  
  # Average across all GCMs for this year
  all_temps <- c()
  for (gcm_col in gcm_cols) {
    all_temps <- c(all_temps, year_data[[gcm_col]])
  }
  all_temps <- all_temps[!is.na(all_temps)]
  
  avg_rr <- compute_avg_rr_by_age(all_temps)
  
  # Compute multiplier
  multiplier <- avg_rr / rr_baseline_by_age
  
  results_list[[as.character(yr)]] <- data.table(
    year = yr,
    age = age_range,
    avg_rr = avg_rr,
    multiplier = multiplier
  )
}

results <- rbindlist(results_list)
results[, year_label := paste0(year)]

cat("\nMultiplier Summary by Year:\n")
print(results[, .(min_mult = min(multiplier), max_mult = max(multiplier), 
                   mult_at_65 = multiplier[age == 65]), by = year])

#------------------------------------------------------------------------------
# Step 9: Save results
#------------------------------------------------------------------------------

cat("\nSaving results...\n")
fwrite(results, sprintf("results_csv/mortality_multiplier_by_age_%s.csv", city_name_lower))

#------------------------------------------------------------------------------
# Step 10: Create visualization
#------------------------------------------------------------------------------

cat("\nCreating visualization...\n")

# Color palette for years
year_colors <- c(
  "2050" = SeaBlue,
  "2075" = ElectricBlue,
  "2099" = OceanBlue
)

p <- ggplot(results, aes(x = age, y = multiplier, color = year_label)) +
  # Baseline reference
  geom_hline(yintercept = 1, linetype = "dashed", color = OceanBlue, alpha = 0.5) +
  # Lines
  geom_line(linewidth = 0.7) +
  # Scales
  scale_color_manual(values = year_colors, name = NULL) +
  scale_x_continuous(breaks = seq(20, 100, by = 10)) +
  scale_y_continuous(limits = multiplier_ylim, labels = scales::number_format(accuracy = 0.01)) +
  # Labels
  labs(
    x = "Age",
    y = "Mortality Multiplier",
    title = sprintf("%s: Mortality Multiplier by Age", city_name),
    subtitle = sprintf("Under RCP %s, relative to 2023 baseline", target_rcp)
  ) +
  # Theme
  theme_ie(base_size = BASE_SIZE) +
  theme(
    legend.position = "bottom",
    legend.margin = margin(t = -5),
    plot.margin = margin(10, 15, 10, 10)
  )

# Save PNG
png_file <- file.path(dir_img, paste0("multi_", city_name_lower, ".png"))
ggsave(png_file, p, width = 6, height = 4, dpi = 300, bg = "white")

# Save PDF
pdf_file <- file.path(dir_img, paste0("multi_", city_name_lower, ".pdf"))
ggsave(pdf_file, p, width = 6, height = 4, device = cairo_pdf)

# Save JPG (referenced by main.tex)
jpg_file <- file.path(dir_img, paste0("multi_", city_name_lower, ".jpg"))
ggsave(jpg_file, p, width = 6, height = 4, dpi = 300, bg = "white")

cat(sprintf("Plot saved to %s\n", pdf_file))

#------------------------------------------------------------------------------
# Step 11: Create decomposition visualizations
#------------------------------------------------------------------------------

cat("\nCreating decomposition visualizations...\n")

# Build results for each component (total, heat, cold)
comp_codes <- c("total", "heat", "cold")
results_decomp_list <- list()

for (comp in comp_codes) {
  old_rr_comp <- rr_component
  rr_component <- comp

  # Recompute baseline RR for this component
  rr_baseline_comp <- compute_avg_rr_by_age(baseline_temps_all)

  for (yr in target_years) {
    year_data <- proj_data[ssp == target_ssp & year == yr]
    all_temps <- c()
    for (gcm_col in gcm_cols) all_temps <- c(all_temps, year_data[[gcm_col]])
    all_temps <- all_temps[!is.na(all_temps)]

    avg_rr <- compute_avg_rr_by_age(all_temps)
    multiplier <- avg_rr / rr_baseline_comp

    results_decomp_list[[paste0(comp, '_', yr)]] <- data.table(
      year = yr,
      year_label = paste0(yr),
      age = age_range,
      avg_rr = avg_rr,
      multiplier = multiplier,
      component = toupper(substr(comp, 1, 1)) # placeholder, will map below
    )
  }

  rr_component <- old_rr_comp
}

results_decomp <- rbindlist(results_decomp_list)
# Map component codes to labels
results_decomp[, component := fifelse(component == "T", "Total",
                             fifelse(component == "H", "Heat", "Cold"))]

component_colors <- c(
  "Heat"  = WarmRed,
  "Total" = NeutralGrey,
  "Cold"  = CoolBlue
)

# --- Plot A: Faceted by year, lines colored by component ---

p_facet <- ggplot(results_decomp, aes(x = age, y = multiplier, color = component)) +
  geom_hline(yintercept = 1, linetype = "dashed", color = OceanBlue, alpha = 0.4) +
  geom_line(linewidth = 0.7) +
  facet_wrap(~ year, ncol = 3) +
  scale_color_manual(values = component_colors, name = NULL) +
  scale_x_continuous(breaks = seq(20, 100, by = 20)) +
  scale_y_continuous(limits = multiplier_ylim, labels = scales::number_format(accuracy = 0.01)) +
  labs(
    x = "Age",
    y = "Mortality Multiplier",
    title = sprintf("%s: Mortality Multiplier Decomposition by Age", city_name),
    subtitle = sprintf("Under RCP 7.0, relative to %s baseline", baseline_temp_label)
  ) +
  theme_ie(base_size = BASE_SIZE)  +
  theme(
    legend.position = "bottom",
    legend.margin = margin(t = -5),
    strip.text = element_text(face = "bold", color = OceanBlue, size = BASE_SIZE),
    plot.margin = margin(10, 15, 10, 10)
  )

ggsave(file.path(dir_img, sprintf("multiplier_decomposition_by_year_%s.png", city_name_lower)), p_facet,
       width = 9, height = 4, dpi = 300, bg = "white")
ggsave(file.path(dir_img, sprintf("multiplier_decomposition_by_year_%s.pdf", city_name_lower)), p_facet,
       width = 9, height = 4, device = cairo_pdf)
cat(sprintf("  Saved multiplier_decomposition_by_year_%s.{png,pdf}\n", city_name_lower))

# --- Plot B: 2099 only, all three components (single clean panel) ---

p_2099 <- ggplot(results_decomp[year == 2099], aes(x = age, y = multiplier, color = component)) +
  geom_hline(yintercept = 1, linetype = "dashed", color = OceanBlue, alpha = 0.4) +
  geom_line(linewidth = 0.9) +
  scale_color_manual(values = component_colors, name = NULL) +
  scale_x_continuous(breaks = seq(20, 100, by = 10)) +
  scale_y_continuous(limits = multiplier_ylim, labels = scales::number_format(accuracy = 0.01)) +
  labs(
    x = "Age",
    y = "Mortality Multiplier",
    title = sprintf("%s: Heat / Cold / Total Mortality Multiplier (2099)", city_name),
    subtitle = sprintf("Under RCP 7.0, relative to %s baseline", baseline_temp_label)
  ) +
  theme_ie(base_size = BASE_SIZE)  +
  theme(
    legend.position = "bottom",
    legend.margin = margin(t = -5),
    plot.margin = margin(10, 15, 10, 10)
  )

ggsave(file.path(dir_img, sprintf("multiplier_decomposition_2099_%s.png", city_name_lower)), p_2099,
       width = 6, height = 4, dpi = 300, bg = "white")
ggsave(file.path(dir_img, sprintf("multiplier_decomposition_2099_%s.pdf", city_name_lower)), p_2099,
       width = 6, height = 4, device = cairo_pdf)
cat(sprintf("  Saved multiplier_decomposition_2099_%s.{png,pdf}\n", city_name_lower))

# --- Plot C: Heat-only by year (backward-compatible sample_multi) ---

p_heat <- ggplot(results_decomp[component == "Heat"],
                 aes(x = age, y = multiplier, color = year_label)) +
  geom_hline(yintercept = 1, linetype = "dashed", color = OceanBlue, alpha = 0.5) +
  geom_line(linewidth = 0.7) +
  scale_color_manual(values = c("2050" = SeaBlue, "2075" = ElectricBlue, "2099" = OceanBlue),
                     name = NULL) +
  scale_x_continuous(breaks = seq(20, 100, by = 10)) +
  scale_y_continuous(limits = multiplier_ylim, labels = scales::number_format(accuracy = 0.01)) +
  labs(
    x = "Age",
    y = "Mortality Multiplier",
    title = sprintf("%s: Heat Mortality Multiplier by Age", city_name),
    subtitle = sprintf("Under RCP 7.0, relative to %s baseline", baseline_temp_label)
  ) +
  theme_ie(base_size = BASE_SIZE)  +
  theme(
    legend.position = "bottom",
    legend.margin = margin(t = -5),
    plot.margin = margin(10, 15, 10, 10)
  )

ggsave(file.path(dir_img, sprintf("sample_multi_%s.png", city_name_lower)), p_heat,
       width = 6, height = 4, dpi = 300, bg = "white")
ggsave(file.path(dir_img, sprintf("sample_multi_%s.pdf", city_name_lower)), p_heat,
       width = 6, height = 4, device = cairo_pdf)
ggsave(file.path(dir_img, sprintf("sample_multi_%s.jpg", city_name_lower)), p_heat,
       width = 6, height = 4, dpi = 300, bg = "white")
cat(sprintf("  Saved sample_multi_%s.{png,pdf,jpg}\n", city_name_lower))

cat("\nDone!\n")
