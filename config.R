################################################################################
#
# City Configuration
#
# This file defines the target city for all analyses. All pipeline scripts
# source this file to get the city parameters.
#
# To analyse a different city, change the parameters below.
# The URAU_CODE must match an entry in data/coefs.csv and the projected
# temperature parquet. The NUTS3 code is used for Eurostat EUROPOP2019
# regional mortality projections.
#
################################################################################

# ---- City identifiers ----
city_name <- "Rome"  # City name (for labeling outputs)

# Decide city_code and nuts3_code based on city_name
if (city_name == "Bucharest") {
  city_code <- "RO001C"
  nuts3_code <- "RO321"
} else if (city_name == "Helsinki") {
  city_code <- "FI001C"
  nuts3_code <- "FI1B1"
} else if (city_name == "Rome") {
  city_code <- "IT001C"
  nuts3_code <- "ITI43"
} else {
  stop("City not recognized. Please update config.R with the correct city_code and nuts3_code for the specified city_name.")
}

# ---- Output directories ----
dir_img <- "results_img"
dir_csv <- "results_csv"

# ---- Cohort parameters ----
cohort_start_age  <- 20      # Starting age of the cohort
cohort_start_year <- 2019    # Calendar year at cohort start
cohort_end_year   <- 2099    # Calendar year at cohort end

# ---- EPV table controls (editable) ----
# Controls for the two EPV tables produced by compute_cohort_lifetable_financial.R
#  - epv_discount_*: parameters for the discount-rate sweep table
#  - epv_age_year_*: parameters for the age/year table
epv_discount_age     <- 60                    # Age used in epv_discount table
epv_discount_year    <- 2025                  # Year used in epv_discount table
epv_discount_interests <- c(0.00, 0.02, 0.04) # Vector of annual interests for discount table

epv_age_year_ages    <- c(20, 40, 60)         # Ages to compute in epv_age_year table
epv_age_year_years   <- c(2025, 2050)         # Years to compute in epv_age_year table
epv_age_year_interest <- 0.00                 # Single interest used for epv_age_year computations

# ---- Global plotting defaults ----
# Controls base font size used by `theme_ie()` across plotting scripts.
# Increase this to enlarge text in all generated PNG/PDF figures.
plot_base_size <- 20

# ---- Interest rate for simulation ----
interest_rate   <- 0.02      # 2% annual discount rate
discount_factor <- 1 / (1 + interest_rate)

# ---- Age groups (for RR coefficients) ----
agebreaks    <- c(20, 45, 65, 75, 85, Inf)
agelabs      <- c("20-44", "45-64", "65-74", "75-84", "85+")
age_midpoints <- c(32.5, 55, 70, 80, 92.5)

# ---- Exposure-response function specification ----
varfun    <- "bs"
vardegree <- 2
varper    <- c(10, 75, 90)

# ---- Climate model settings ----
gcmexcl <- c("CMCC_CM2_SR5", "TaiESM1")

# ---- RCP / SSP scenarios ----
ssp_codes  <- c("1", "2", "3", "5")
rcp_labels <- c(
    "1" = "RCP 2.6",
    "2" = "RCP 4.5",
    "3" = "RCP 7.0",
    "5" = "RCP 8.5")

# ---- RR component for mortality multiplier ----
# "total"  = full temperature-mortality curve (heat + cold effects)
# "heat"   = heat-only: RR kept for days > MMT, set to 1 for cold days
#            (isolates climate-change-driven heat risk; removes cold offset)
# "cold"   = cold-only: RR kept for days <= MMT, set to 1 for heat days
rr_component <- "heat"

# ---- Adaptation scenarios (heat-risk attenuation by 2100) ----
adaptation_levels <- c(0, 0.50, 0.90)
adaptation_labels <- c("0%", "50%", "90%")

# ---- Adaptation scenarios (heat-risk attenuation by 2100) ----
# `adaptation_levels` removed — the simplified EPV pipeline only uses
# `adaptation_labels` to select the default adaptation scenario.
adaptation_labels <- c("0%", "20%", "50%")

# ---- Adaptation time parameters ----
t0_adapt <- 2020
tf_adapt <- 2100

# ---- Historical reference period (for RR coefficient derivation) ----
histrange       <- c(2000, 2014)
hist_ref_period <- 2000:2014

# ---- Baseline temperature period (for mortality multiplier normalization) ----
# Uses GCM climatological average over this period as the reference RR.
# A 30-year average (WMO climate normal) is more robust than a single year.
# Years 1981-2014 come from ssp=="hist", years 2015+ from early projections.
baseline_temp_period <- 1990:2019
baseline_temp_label  <- "1990-2019"

# ---- Temperature percentiles ----
predper <- c(seq(0, 1, 0.1), 2:98, seq(99, 100, 0.1))

# ---- Radix for life tables ----
radix <- 100000

# ---- Derived file paths (based on city_name) ----
city_name_lower <- tolower(city_name)

# Ensure output directory exists
if (!dir.exists(dir_img)) dir.create(dir_img, recursive = TRUE)
if (!dir.exists("results_csv")) dir.create("results_csv", recursive = TRUE)
if (!dir.exists(dir_csv)) dir.create(dir_csv, recursive = TRUE)

cat(sprintf("Config loaded: %s (%s / %s)\n", city_name, city_code, nuts3_code))
