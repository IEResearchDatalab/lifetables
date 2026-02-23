################################################################################
#
# Mortality Multiplier by Age for Different Cities (Year 2075)
# 
# This script computes the mortality multiplier for single-year ages (20-100)
# interpolated from age-group RR curves, for the year 2075, for three cities:
# Helsinki, Bucharest, and Rome.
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

# Cities to compare (codes must match data/coefs.csv and tmeanproj.gz.parquet)
cities <- list(
  list(name = "Helsinki", code = "FI001C"),
  list(name = "Bucharest", code = "RO001C"),
  list(name = "Rome", code = "IT001C")
)

# Target year for comparison
plot_year <- 2075

# Single-year age range
age_range <- 20:100

# Use RCP 7.0 for this visualization (high scenario)
target_ssp <- "3"
ssp_to_rcp <- list(
  "1" = "2.6",
  "2" = "4.5",
  "3" = "7.0",
  "5" = "8.5"
)
target_rcp <- ssp_to_rcp[[target_ssp]]

multiplier_ylim <- c(0.96, 1.22)

#------------------------------------------------------------------------------
# Function to compute multiplier for a city
#------------------------------------------------------------------------------
compute_city_multiplier <- function(city_name, city_code) {
  # Load projected temperature data
  proj_data <- open_dataset("data/tmeanproj.gz.parquet") %>%
    filter(URAU_CODE == city_code) %>%
    collect() %>%
    as.data.table()
  proj_data[, year := year(date)]
  gcm_cols <- names(proj_data)[grepl("^tas_", names(proj_data))]
  gcm_cols <- gcm_cols[!gsub("tas_", "", gcm_cols) %in% gcmexcl]

  # Load RR coefficients for all age groups
  coefs_all <- fread("data/coefs.csv")
  coefs_city <- coefs_all[URAU_CODE == city_code]

  # Define basis function parameters using historical data
  hist_data <- proj_data[ssp == "hist"]
  hist_temps <- unlist(hist_data[, ..gcm_cols], use.names = FALSE)
  hist_temps <- hist_temps[!is.na(hist_temps)]
  if (length(hist_temps) == 0 || any(!is.finite(hist_temps))) {
    stop(sprintf("No valid historical temperature data for city %s (%s). Please check data/tmeanproj.gz.parquet and ensure the city code and GCM columns are correct.", city_name, city_code))
  }
  varknots <- quantile(hist_temps, varper / 100, na.rm = TRUE)
  varbound <- range(hist_temps, na.rm = TRUE)
  if (any(!is.finite(varbound))) {
    stop(sprintf("Invalid temperature range for city %s (%s): varbound = %s. Please check the input data.", city_name, city_code, paste(varbound, collapse=", ")))
  }
  argvar <- list(fun = varfun, degree = vardegree, knots = varknots, Bound = varbound)

  # Compute RR curves for each age group and find MMT
  temp_seq <- seq(varbound[1], varbound[2], by = 0.5)
  n_temp <- length(temp_seq)
  basis <- do.call(onebasis, c(list(x = temp_seq), argvar))
  rr_matrix <- matrix(NA, nrow = n_temp, ncol = length(agelabs))
  mmt_vec <- numeric(length(agelabs))
  for (i in seq_along(agelabs)) {
    age <- agelabs[i]
    coef_row <- coefs_city[agegroup == age]
    coefs <- as.numeric(coef_row[, .(b1, b2, b3, b4, b5)])
    log_rr <- basis %*% coefs
    ind <- temp_seq >= quantile(temp_seq, 0.25) & temp_seq <= quantile(temp_seq, 0.99)
    mmt <- temp_seq[ind][which.min(log_rr[ind])]
    mmt_vec[i] <- mmt
    cenvec <- do.call(onebasis, c(list(x = mmt), argvar))
    log_rr_centered <- log_rr - drop(cenvec %*% coefs)
    rr <- pmax(exp(log_rr_centered), 1)
    rr_matrix[, i] <- as.vector(rr)
  }
  # Interpolate RR to single-year ages
  rr_single_age <- matrix(NA, nrow = n_temp, ncol = length(age_range))
  colnames(rr_single_age) <- age_range
  for (t_idx in seq_len(n_temp)) {
    rr_at_temp <- rr_matrix[t_idx, ]
    rr_interp <- approx(x = age_midpoints, y = rr_at_temp, xout = age_range, rule = 2)$y
    rr_single_age[t_idx, ] <- rr_interp
  }
  mmt_single_age <- approx(x = age_midpoints, y = mmt_vec, xout = age_range, rule = 2)$y

  compute_avg_rr_by_age <- function(temps) {
    temps <- temps[!is.na(temps)]
    if (length(temps) == 0) return(rep(NA_real_, length(age_range)))
    temp_indices <- sapply(temps, function(t) {
      which.min(abs(temp_seq - t))
    })
    rr_vals <- rr_single_age[temp_indices, , drop = FALSE]
    colMeans(rr_vals)
  }

  # Pool daily GCM temperatures over the baseline period
  baseline_hist <- proj_data[ssp == "hist" & year %in% baseline_temp_period]
  baseline_proj <- proj_data[ssp %in% ssp_codes & year %in% baseline_temp_period & year > 2014]
  baseline_temps_all <- c(
    unlist(baseline_hist[, ..gcm_cols], use.names = FALSE),
    unlist(baseline_proj[, ..gcm_cols], use.names = FALSE)
  )
  baseline_temps_all <- baseline_temps_all[!is.na(baseline_temps_all)]
  rr_baseline_by_age <- compute_avg_rr_by_age(baseline_temps_all)

  # Compute for target year
  year_data <- proj_data[ssp == target_ssp & year == plot_year]
  all_temps <- c()
  for (gcm_col in gcm_cols) {
    all_temps <- c(all_temps, year_data[[gcm_col]])
  }
  all_temps <- all_temps[!is.na(all_temps)]
  avg_rr <- compute_avg_rr_by_age(all_temps)
  multiplier <- avg_rr / rr_baseline_by_age

  data.table(
    city = city_name,
    age = age_range,
    multiplier = multiplier
  )
}

#------------------------------------------------------------------------------
# Compute multipliers for all cities
#------------------------------------------------------------------------------
results_list <- list()
for (city in cities) {
  results_list[[city$name]] <- compute_city_multiplier(city$name, city$code)
}
results <- rbindlist(results_list)

#------------------------------------------------------------------------------
# Plot: Mortality Multiplier by Age for Three Cities (Year 2075)
#------------------------------------------------------------------------------

city_colors <- c(
  "Helsinki" = SeaBlue,
  "Bucharest" = WarmRed,
  "Rome" = OceanBlue
)

p <- ggplot(results, aes(x = age, y = multiplier, color = city)) +
  geom_hline(yintercept = 1, linetype = "dashed", color = OceanBlue, alpha = 0.5) +
  geom_line(linewidth = 0.7) +
  scale_color_manual(values = city_colors, name = NULL) +
  scale_x_continuous(breaks = seq(20, 100, by = 10)) +
  scale_y_continuous(limits = multiplier_ylim, labels = scales::number_format(accuracy = 0.01)) +
  labs(
    x = "Age",
    y = "Mortality Multiplier",
    title = "Mortality Multiplier by Age (2075)",
    subtitle = sprintf("Under RCP %s, relative to 2023 baseline", target_rcp)
  ) +
  theme_ie(base_size = BASE_SIZE) +
  theme(
    legend.position = "bottom",
    legend.margin = margin(t = -5),
    plot.margin = margin(10, 15, 10, 10)
  )

# Save PNG
png_file <- file.path(dir_img, "multi_cities_2075.png")
ggsave(png_file, p, width = 6, height = 4, dpi = 300, bg = "white")

# Save PDF
pdf_file <- file.path(dir_img, "multi_cities_2075.pdf")
ggsave(pdf_file, p, width = 6, height = 4, device = cairo_pdf)

# Save JPG
jpg_file <- file.path(dir_img, "multi_cities_2075.jpg")
ggsave(jpg_file, p, width = 6, height = 4, dpi = 300, bg = "white")

cat(sprintf("Plot saved to %s\n", pdf_file))

cat("\nDone!\n")
