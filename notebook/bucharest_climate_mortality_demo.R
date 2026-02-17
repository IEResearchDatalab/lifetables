# # Climate-Adjusted Life Tables for Bucharest
# 
# This notebook demonstrates how to reproduce the Expected Present Value (EPV) tables shown in `main.tex`, using a minimal dataset focused on Bucharest.
# 
# ## Methodology Overview
# 
# 1. **Load baseline mortality projections** (Eurostat EUROPOP2019)
# 2. **Load temperature-mortality relative risk (RR) curves** (from epidemiological studies)
# 3. **Load temperature data** (2023 baseline + climate projections)
# 4. **Compute mortality multipliers** from temperature distributions and RR curves
# 5. **Adjust baseline mortality** using climate multipliers
# 6. **Build cohort life tables** for different scenarios
# 7. **Calculate EPVs** for annuities and life insurance
# 
# ## References
# 
# - Masselot et al. (2025). *Estimating excess mortality from temperature exposure*
# - Eurostat EUROPOP2019 regional projections
# - CMIP6 climate models (bias-corrected)
# Load required libraries
library(data.table)
library(ggplot2)
library(dlnm)      # For relative risk basis functions
library(splines)   # For B-splines
library(scales)    # For pretty formatting

# Set working directory
setwd('/home/daniprec/SHARED/lifetables')

# Helper functions
`%+%` <- function(a, b) paste0(a, b)
mx_to_qx <- function(mx, ax) mx / (1 + (1 - ax) * mx)
qx_to_mx <- function(qx, ax) qx / (1 - (1 - ax) * qx)

cat("Libraries loaded successfully\n")

# ---
# 
# ## Step 1: Load Baseline Mortality Data
# 
# We start with baseline mortality projections from Eurostat. These represent expected mortality rates under **current climate conditions**, incorporating demographic trends but not climate change impacts.
# Load baseline mortality projections
mort_base <- fread('notebook_data/baseline_mortality.csv')

# Filter for ages 20+ (working-age and retirement cohorts)
mort_base <- mort_base[age >= 20]

cat(sprintf("Loaded %d mortality records\n", nrow(mort_base)))
cat(sprintf("Age range: %d-%d\n", min(mort_base$age), max(mort_base$age)))
cat(sprintf("Year range: %d-%d\n", min(mort_base$year), max(mort_base$year)))

# Preview
head(mort_base, 10)

# ### Key Variables
# 
# - **qx**: Probability of death between ages $x$ and $x+1$
# - **mx**: Central death rate (deaths per person-year)
# - **ax**: Fraction of year lived by those who die (typically 0.5)
# 
# Relationship: $q_x = \frac{m_x}{1 + (1 - a_x) \cdot m_x}$
# Visualize mortality improvement over time
sample_ages <- c(20, 40, 60, 80)
plot_data <- mort_base[age %in% sample_ages]

ggplot(plot_data, aes(x = year, y = qx, color = factor(age), group = age)) +
  geom_line(linewidth = 1) +
  scale_y_log10(labels = scales::percent_format()) +
  scale_color_brewer(palette = "Set1", name = "Age") +
  labs(
    title = "Baseline Mortality Projections (No Climate Change)",
    subtitle = "Bucharest - Eurostat EUROPOP2019",
    x = "Year",
    y = "Death Probability (qx, log scale)"
  ) +
  theme_minimal(base_size = 12)

# ---
# 
# ## Step 2: Load Relative Risk Coefficients
# 
# The temperature-mortality relationship is captured by **relative risk (RR) curves**, estimated using distributed lag non-linear models (DLNM) on historical data.
# 
# $$\text{RR}_h(T) = \exp\left(\sum_{k=1}^5 b_{h,k} \cdot B_k(T)\right)$$
# 
# where $B_k(T)$ are B-spline basis functions and $b_{h,k}$ are the coefficients for age group $h$.
# Load RR coefficients
rr_coefs <- fread('notebook_data/rr_coefficients.csv')

cat(sprintf("Loaded RR coefficients for %d age groups\n", nrow(rr_coefs)))
print(rr_coefs)

# ### Configuration Parameters
# 
# These match the parameters used in the main analysis (see `config.R`):
# Age group definitions
agebreaks <- c(20, 45, 65, 75, 85, Inf)
agelabs <- c("20-44", "45-64", "65-74", "75-84", "85+")
age_midpoints <- c(32.5, 55, 70, 80, 92.5)

# Spline parameters
varfun <- "bs"      # B-spline basis
vardegree <- 2      # Quadratic
varper <- c(10, 75, 90)  # Knot positions (percentiles)

cat("Configuration loaded\n")

# ---
# 
# ## Step 3: Load Temperature Data
# 
# We need two temperature datasets:
# 
# 1. **2023 baseline** (ERA5 reanalysis) - reference year
# 2. **Future projections** (CMIP6 climate models) - under different RCP scenarios
# Load 2023 baseline temperature
temp_2023 <- fread('notebook_data/temp_2023_baseline.csv')
temp_2023[, date := as.Date(date)]

cat(sprintf("2023 temperature: %d days\n", nrow(temp_2023)))
cat(sprintf("  Mean: %.2f°C\n", mean(temp_2023$tmean)))
cat(sprintf("  Range: [%.2f, %.2f]°C\n", min(temp_2023$tmean), max(temp_2023$tmean)))

# Load future projections
temp_proj <- fread('notebook_data/temp_projections.csv')
temp_proj[, date := as.Date(date)]

cat(sprintf("\nProjected temperature: %d records\n", nrow(temp_proj)))
cat(sprintf("  Scenarios: %s\n", paste(unique(temp_proj$scenario), collapse = ", ")))
cat(sprintf("  Years: %s\n", paste(sort(unique(temp_proj$year)), collapse = ", ")))

# Visualize temperature evolution
temp_summary <- temp_proj[scenario != "Historical", .(
  mean_temp = mean(temp_mean),
  p10 = quantile(temp_mean, 0.1),
  p90 = quantile(temp_mean, 0.9)
), by = .(year, scenario)]

baseline_mean <- mean(temp_2023$tmean)

ggplot(temp_summary, aes(x = year, y = mean_temp, color = scenario, fill = scenario)) +
  geom_hline(yintercept = baseline_mean, linetype = "dashed", color = "gray30") +
  geom_ribbon(aes(ymin = p10, ymax = p90), alpha = 0.2, color = NA) +
  geom_line(linewidth = 1.2) +
  geom_point(size = 2) +
  annotate("text", x = 2025, y = baseline_mean + 0.5, 
           label = "2023 Baseline", hjust = 0, size = 3) +
  scale_color_manual(values = c("RCP 2.6" = "#2166ac", 
                                 "RCP 4.5" = "#fee08b", 
                                 "RCP 7.0" = "#d73027")) +
  scale_fill_manual(values = c("RCP 2.6" = "#2166ac", 
                                "RCP 4.5" = "#fee08b", 
                                "RCP 7.0" = "#d73027")) +
  labs(
    title = "Temperature Projections for Bucharest",
    subtitle = "Multi-GCM ensemble mean (ribbon: 10th-90th percentile)",
    x = "Year",
    y = "Mean Annual Temperature (°C)"
  ) +
  theme_minimal(base_size = 12) +
  theme(legend.position = "bottom")

# ---
# 
# ## Step 4: Compute Relative Risk Curves
# 
# We reconstruct the RR curves from the spline coefficients. This requires:
# 
# 1. Defining the basis function parameters (knots, boundaries)
# 2. Computing the basis matrix for a temperature sequence
# 3. Applying coefficients to get log(RR), then exponentiating
# 4. Centering at the minimum mortality temperature (MMT)
# Define basis parameters from 2023 temperature distribution
varknots <- quantile(temp_2023$tmean, varper / 100, na.rm = TRUE)
varbound <- range(temp_2023$tmean)

cat(sprintf("Temperature range: %.2f to %.2f°C\n", varbound[1], varbound[2]))
cat(sprintf("Knots at: %s\n", paste(sprintf("%.1f°C", varknots), collapse = ", ")))

# Create temperature sequence for evaluation
temp_seq <- seq(varbound[1], varbound[2], by = 0.5)
n_temp <- length(temp_seq)

# Build basis matrix
argvar <- list(fun = varfun, degree = vardegree, knots = varknots, Bound = varbound)
basis <- do.call(onebasis, c(list(x = temp_seq), argvar))

cat(sprintf("\nBasis matrix: %d temperatures × %d basis functions\n", 
            nrow(basis), ncol(basis)))

# Compute RR curves for each age group
rr_list <- list()
mmt_vec <- numeric(nrow(rr_coefs))

for (i in 1:nrow(rr_coefs)) {
  age <- rr_coefs$agegroup[i]
  coefs <- as.numeric(rr_coefs[i, .(b1, b2, b3, b4, b5)])
  
  # Compute log(RR)
  log_rr <- basis %*% coefs
  
  # Find MMT (minimum mortality temperature) in 25th-99th percentile range
  ind <- temp_seq >= quantile(temp_seq, 0.25) & temp_seq <= quantile(temp_seq, 0.99)
  mmt <- temp_seq[ind][which.min(log_rr[ind])]
  
  # Center at MMT (so RR(MMT) = 1)
  cenvec <- do.call(onebasis, c(list(x = mmt), argvar))
  log_rr_centered <- log_rr - drop(cenvec %*% coefs)
  rr <- pmax(exp(log_rr_centered), 1)  # Ensure RR >= 1
  
  rr_list[[age]] <- data.table(
    agegroup = age,
    temperature = temp_seq,
    RR = as.vector(rr),
    MMT = mmt
  )
  
  mmt_vec[i] <- mmt
}

rr_curves <- rbindlist(rr_list)

cat("\nMinimum Mortality Temperatures (MMT) by age group:\n")
for (i in 1:nrow(rr_coefs)) {
  cat(sprintf("  %s: %.1f°C\n", rr_coefs$agegroup[i], mmt_vec[i]))
}

# Visualize RR curves
ggplot(rr_curves, aes(x = temperature, y = RR, color = agegroup)) +
  geom_hline(yintercept = 1, linetype = "dashed", color = "gray50") +
  geom_line(linewidth = 1.2) +
  geom_point(aes(x = MMT, y = 1), size = 3, shape = 21, fill = "white") +
  scale_color_brewer(palette = "Set1", name = "Age Group") +
  scale_y_log10() +
  labs(
    title = "Temperature-Mortality Relative Risk Curves",
    subtitle = "Bucharest (points show minimum mortality temperature)",
    x = "Daily Mean Temperature (°C)",
    y = "Relative Risk (log scale)",
    caption = "Source: Masselot et al. (2025)"
  ) +
  theme_minimal(base_size = 12) +
  theme(legend.position = "bottom")

# ### Interpretation
# 
# - **MMT** (minimum mortality temperature): The temperature at which mortality is lowest
# - **Cold effect**: RR > 1 for temperatures below MMT
# - **Heat effect**: RR > 1 for temperatures above MMT
# - **Age sensitivity**: Older age groups show stronger responses to both heat and cold
# ---
# 
# ## Step 5: Interpolate RR to Single-Year Ages
# 
# RR curves are available for 5-year age groups. We interpolate to single-year ages (20-100) to match the mortality table resolution.
# 
# **Method**: Interpolate excess risk ($\text{ER} = \text{RR} - 1$) on the log scale to preserve monotonicity.
# Create RR matrix: rows = temperature, columns = age groups
rr_matrix <- matrix(NA, nrow = n_temp, ncol = length(agelabs))
colnames(rr_matrix) <- agelabs

for (i in seq_along(agelabs)) {
  age <- agelabs[i]
  rr_matrix[, i] <- rr_curves[agegroup == age, RR]
}

# Interpolate to single-year ages
age_range <- 20:100
rr_single_age <- matrix(NA, nrow = n_temp, ncol = length(age_range))
colnames(rr_single_age) <- as.character(age_range)

# Compute excess risk on log scale
epsilon <- 0.001
er_matrix <- rr_matrix - 1
log_er_matrix <- log(er_matrix + epsilon)

# Interpolate for each temperature
for (i in 1:n_temp) {
  # Interpolate log(ER) across age midpoints
  log_er_interp <- approx(
    x = age_midpoints,
    y = log_er_matrix[i, ],
    xout = age_range,
    rule = 2  # Use endpoints for extrapolation
  )$y
  
  # Convert back: RR = 1 + exp(log(ER))
  er_interp <- exp(log_er_interp) - epsilon
  rr_single_age[i, ] <- 1 + er_interp
}

cat(sprintf("Interpolated RR matrix: %d temperatures × %d ages\n", 
            nrow(rr_single_age), ncol(rr_single_age)))

# Visualize interpolated RR surface
rr_surface <- expand.grid(
  temperature = temp_seq,
  age = age_range
)
rr_surface$RR <- c(rr_single_age)

ggplot(rr_surface, aes(x = temperature, y = age, fill = RR)) +
  geom_raster(interpolate = TRUE) +
  geom_contour(aes(z = RR), color = "white", alpha = 0.3, bins = 10) +
  scale_fill_viridis_c(option = "magma", direction = -1, trans = "log",
                       breaks = c(1, 1.5, 2, 3, 5)) +
  labs(
    title = "Temperature-Mortality Relative Risk Surface",
    subtitle = "Bucharest (interpolated to single-year ages)",
    x = "Daily Mean Temperature (°C)",
    y = "Age",
    fill = "Relative\nRisk"
  ) +
  theme_minimal(base_size = 12)

# ---
# 
# ## Step 6: Compute Annual Mean Relative Risk
# 
# For each year and climate scenario, we compute the **annual mean RR** by averaging RR values over the daily temperature distribution:
# 
# $$\overline{\text{RR}}_x(y) = \frac{1}{365} \sum_{d=1}^{365} \text{RR}_x(T_d)$$
# 
# where $T_d$ is the daily mean temperature.
# Function to compute annual mean RR by age
compute_avg_rr_by_age <- function(temp_vector) {
  # Round temperatures to match our grid
  temp_rounded <- round(temp_vector * 2) / 2  # Round to nearest 0.5°C
  
  # Clamp to valid range
  temp_rounded <- pmax(varbound[1], pmin(varbound[2], temp_rounded))
  
  # Find indices in temp_seq
  temp_indices <- match(temp_rounded, temp_seq)
  
  # Average RR across all days for each age
  avg_rr <- colMeans(rr_single_age[temp_indices, , drop = FALSE])
  
  return(avg_rr)
}

# Compute baseline RR (2023)
rr_2023_by_age <- compute_avg_rr_by_age(temp_2023$tmean)

cat("2023 Baseline RR by age:\n")
cat(sprintf("  Age 20: %.4f\n", rr_2023_by_age["20"]))
cat(sprintf("  Age 40: %.4f\n", rr_2023_by_age["40"]))
cat(sprintf("  Age 60: %.4f\n", rr_2023_by_age["60"]))
cat(sprintf("  Age 80: %.4f\n", rr_2023_by_age["80"]))
cat(sprintf("  Range: [%.4f, %.4f]\n", min(rr_2023_by_age), max(rr_2023_by_age)))

# ---
# 
# ## Step 7: Compute Mortality Multipliers
# 
# The **mortality multiplier** represents the change in mortality risk relative to the 2023 baseline:
# 
# $$\text{Multiplier}_{x,y} = \frac{\overline{\text{RR}}_x(y)}{\overline{\text{RR}}_x(2023)}$$
# 
# By construction, all multipliers equal 1.0 in the baseline year (2023).
# Option 1: Use pre-computed multipliers (if available)
if (file.exists('notebook_data/mortality_multipliers.csv')) {
  
  cat("Loading pre-computed mortality multipliers...\n")
  multipliers <- fread('notebook_data/mortality_multipliers.csv')
  
  # Map SSP codes to RCP labels
  multipliers[, scenario := fcase(
    grepl("2.6", rcp), "RCP 2.6",
    grepl("4.5", rcp), "RCP 4.5",
    grepl("7.0", rcp), "RCP 7.0",
    default = rcp
  )]
  
  cat(sprintf("Loaded %d multiplier records\n", nrow(multipliers)))
  
} else {
  
  cat("Computing mortality multipliers from temperature projections...\n")
  cat("(This may take a few minutes)\n\n")
  
  multipliers_list <- list()
  
  for (scen in unique(temp_proj$scenario)) {
    if (scen == "Historical") next
    
    cat(sprintf("  Processing %s...\n", scen))
    scen_data <- temp_proj[scenario == scen]
    
    for (yr in unique(scen_data$year)) {
      year_data <- scen_data[year == yr]
      
      # Compute annual mean RR
      avg_rr <- compute_avg_rr_by_age(year_data$temp_mean)
      
      # Compute multiplier
      multiplier <- avg_rr / rr_2023_by_age
      
      multipliers_list[[length(multipliers_list) + 1]] <- data.table(
        year = yr,
        age = as.integer(names(multiplier)),
        scenario = scen,
        adaptation = "0%",  # No adaptation in this simplified version
        avg_rr = avg_rr,
        multiplier = multiplier
      )
    }
  }
  
  multipliers <- rbindlist(multipliers_list)
  
  # Add 2023 baseline (multiplier = 1)
  baseline <- CJ(
    year = 2023,
    age = 20:100,
    scenario = unique(multipliers$scenario),
    adaptation = "0%"
  )
  baseline[, avg_rr := rr_2023_by_age[as.character(age)], by = age]
  baseline[, multiplier := 1.0]
  
  multipliers <- rbind(baseline, multipliers)
  
  cat(sprintf("\nComputed %d multiplier records\n", nrow(multipliers)))
}

# Visualize multipliers over time
sample_ages <- c(20, 40, 60, 80)
plot_data <- multipliers[age %in% sample_ages & adaptation == "0%"]

ggplot(plot_data, aes(x = year, y = multiplier, color = factor(age), group = age)) +
  geom_hline(yintercept = 1, linetype = "dashed", color = "gray30") +
  geom_line(linewidth = 1) +
  geom_point(size = 1.5) +
  facet_wrap(~ scenario, ncol = 3) +
  scale_color_brewer(palette = "Set1", name = "Age") +
  labs(
    title = "Climate-Driven Mortality Multipliers",
    subtitle = "Relative to 2023 baseline (no adaptation)",
    x = "Year",
    y = "Mortality Multiplier",
    caption = "Values > 1 indicate increased mortality risk; values < 1 indicate decreased risk"
  ) +
  theme_minimal(base_size = 11) +
  theme(legend.position = "bottom")

# ### Interpretation
# 
# - **Multiplier > 1**: Climate change increases mortality risk
# - **Multiplier < 1**: Climate change decreases mortality risk (rare, but possible if warming reduces cold-related deaths more than it increases heat-related deaths)
# - **Age gradient**: Older ages typically show larger multipliers (higher sensitivity to temperature)
# ---
# 
# ## Step 8: Build Cohort Life Tables
# 
# We now construct **cohort life tables** that follow a birth cohort through time, applying:
# 
# 1. **Baseline mortality improvement** (from Eurostat projections)
# 2. **Climate adjustment** (from mortality multipliers)
# 
# $$m_{x,t}^{\text{climate}} = m_{x,t}^{\text{baseline}} \times \text{Multiplier}_{x,t}$$
# Parameters for cohort starting at age 20 in 2025
cohort_start_age <- 20
cohort_start_year <- 2025
cohort_end_year <- 2099

# Scenarios to compute
scenarios <- c("RCP 2.6", "RCP 4.5", "RCP 7.0")

cat(sprintf("Building cohort life tables...\n"))
cat(sprintf("  Start: Age %d in %d\n", cohort_start_age, cohort_start_year))
cat(sprintf("  End: Age %d in %d\n", 
            cohort_start_age + (cohort_end_year - cohort_start_year), cohort_end_year))
cat(sprintf("  Scenarios: %s\n", paste(scenarios, collapse = ", ")))

# Function to get qx sequence for a cohort
get_qx_sequence <- function(age0, year0, scenario_label = NA_character_, max_steps = 200) {
  
  seq_qx <- numeric(0)
  
  # Precompute last available year by age in mortality projections
  max_year_by_age <- mort_base[, .(ymax = max(year, na.rm = TRUE)), by = age]
  
  for (k in 0:(max_steps - 1)) {
    a <- age0 + k
    y <- year0 + k
    
    # Check if age is in projections
    if (!(a %in% max_year_by_age$age)) break
    ymax <- max_year_by_age[age == a, ymax]
    if (is.na(ymax)) break
    
    # Clamp year to available range
    y_use <- ifelse(y > ymax, ymax, y)
    
    # Get baseline mortality
    tmp <- mort_base[year == y_use & age == a]
    if (nrow(tmp) == 0) break
    
    mx_base <- tmp$mx[1]
    ax_base <- tmp$ax[1]
    
    # Apply climate adjustment if scenario provided
    if (!is.na(scenario_label)) {
      # Look for exact year multiplier
      mtmp <- multipliers[year == y_use & age == a & 
                          scenario == scenario_label & adaptation == "0%"]
      
      # Fallback to last available year for this age/scenario
      if (nrow(mtmp) == 0 || is.na(mtmp$multiplier[1])) {
        mtmp2 <- multipliers[age == a & scenario == scenario_label & adaptation == "0%"]
        if (nrow(mtmp2) == 0) break
        mtmp <- mtmp2[which.max(mtmp2$year)]
      }
      
      # Adjust mortality
      mx_clim <- mx_base * mtmp$multiplier[1]
      qx_clim <- mx_to_qx(mx_clim, ax_base)
      seq_qx <- c(seq_qx, qx_clim)
      
    } else {
      # Baseline (no climate adjustment)
      qx_base <- tmp$qx[1]
      seq_qx <- c(seq_qx, qx_base)
    }
  }
  
  return(seq_qx)
}

cat("Function defined: get_qx_sequence()\n")

# ---
# 
# ## Step 9: Compute Expected Present Values (EPVs)
# 
# We calculate EPVs for two products:
# 
# ### 9.1 Whole Life Annuity-Due
# 
# $$\ddot{a}_x = \sum_{k=0}^{\infty} v^k \cdot {}_k p_x$$
# 
# where:
# - $v = (1+i)^{-1}$ is the discount factor
# - ${}_k p_x = \prod_{j=0}^{k-1} (1 - q_{x+j})$ is the survival probability to age $x+k$
# 
# ### 9.2 Whole Life Insurance
# 
# $$A_x = \sum_{k=0}^{\infty} v^{k+1} \cdot {}_k p_x \cdot q_{x+k}$$
# EPV calculation functions

annuity_due_epv <- function(qx_vec, i) {
  if (length(qx_vec) == 0) return(NA_real_)
  
  # Remove trailing NAs
  if (any(is.na(qx_vec))) qx_vec <- qx_vec[1:(which(is.na(qx_vec))[1] - 1)]
  if (length(qx_vec) == 0) return(NA_real_)
  
  px <- 1 - qx_vec
  n <- length(qx_vec)
  
  # k-year survival probabilities
  kpx <- cumprod(c(1, px[-n]))
  
  ks <- 0:(n - 1)
  v <- 1 / (1 + i)
  
  sum(v^ks * kpx)
}

insurance_epv <- function(qx_vec, i) {
  if (length(qx_vec) == 0) return(NA_real_)
  
  if (any(is.na(qx_vec))) qx_vec <- qx_vec[1:(which(is.na(qx_vec))[1] - 1)]
  if (length(qx_vec) == 0) return(NA_real_)
  
  px <- 1 - qx_vec
  n <- length(qx_vec)
  
  kpx <- cumprod(c(1, px[-n]))
  
  ks <- 0:(n - 1)
  v <- 1 / (1 + i)
  
  sum(v^(ks + 1) * kpx * qx_vec)
}

cat("EPV functions defined\n")

# ---
# 
# ## Step 10: Reproduce EPV Tables from main.tex
# 
# We now compute the two tables shown in the paper:
# 
# 1. **Table 1**: EPVs by age and year (interest rate = 0%)
# 2. **Table 2**: EPVs by discount rate (fixed age = 60, year = 2025)
# Table 1: EPVs by age and year
cat("Computing Table 1: EPVs by Age and Year\n")

ages_table1 <- c(20, 40, 60)
years_table1 <- c(2025, 2050)
interest_table1 <- 0.00

epv_age_year <- data.table()

for (age0 in ages_table1) {
  for (year0 in years_table1) {
    
    # Baseline (no climate change)
    qx_base <- get_qx_sequence(age0, year0, NA_character_)
    ann_base <- annuity_due_epv(qx_base, interest_table1)
    ins_base <- insurance_epv(qx_base, interest_table1)
    
    # Climate scenarios
    for (scen in scenarios) {
      qx_clim <- get_qx_sequence(age0, year0, scen)
      ann_clim <- annuity_due_epv(qx_clim, interest_table1)
      ins_clim <- insurance_epv(qx_clim, interest_table1)
      
      epv_age_year <- rbind(epv_age_year, data.table(
        product = "Annuity",
        age = age0,
        year = year0,
        scenario = scen,
        EPV_base = ann_base,
        EPV_climate = ann_clim,
        delta = ann_clim - ann_base,
        pct_change = 100 * (ann_clim - ann_base) / ann_base
      ))
      
      epv_age_year <- rbind(epv_age_year, data.table(
        product = "Insurance",
        age = age0,
        year = year0,
        scenario = scen,
        EPV_base = ins_base,
        EPV_climate = ins_clim,
        delta = ins_clim - ins_base,
        pct_change = 100 * (ins_clim - ins_base) / ins_base
      ))
    }
  }
}

cat("Table 1 computed\n")

# Display Table 1
cat("\n=== TABLE 1: EPVs by Age and Year (i = 0%) ===\n\n")

table1_display <- epv_age_year[, .(
  Product = product,
  Age = age,
  Year = year,
  Scenario = scenario,
  Baseline = sprintf("%.3f", EPV_base),
  Climate = sprintf("%.3f", EPV_climate),
  Delta = sprintf("%+.3f", delta),
  `% Change` = sprintf("%+.2f%%", pct_change)
)]

print(table1_display, nrows = 50)

# Table 2: EPVs by discount rate
cat("\nComputing Table 2: EPVs by Discount Rate\n")

age_table2 <- 60
year_table2 <- 2025
discount_rates <- c(0.00, 0.02, 0.04)

epv_discount <- data.table()

for (i in discount_rates) {
  
  # Baseline
  qx_base <- get_qx_sequence(age_table2, year_table2, NA_character_)
  ann_base <- annuity_due_epv(qx_base, i)
  ins_base <- insurance_epv(qx_base, i)
  
  # Climate scenarios
  for (scen in scenarios) {
    qx_clim <- get_qx_sequence(age_table2, year_table2, scen)
    ann_clim <- annuity_due_epv(qx_clim, i)
    ins_clim <- insurance_epv(qx_clim, i)
    
    epv_discount <- rbind(epv_discount, data.table(
      product = "Annuity",
      interest = sprintf("%.0f%%", i * 100),
      scenario = scen,
      EPV_base = ann_base,
      EPV_climate = ann_clim,
      delta = ann_clim - ann_base,
      pct_change = 100 * (ann_clim - ann_base) / ann_base
    ))
    
    epv_discount <- rbind(epv_discount, data.table(
      product = "Insurance",
      interest = sprintf("%.0f%%", i * 100),
      scenario = scen,
      EPV_base = ins_base,
      EPV_climate = ins_clim,
      delta = ins_clim - ins_base,
      pct_change = 100 * (ins_clim - ins_base) / ins_base
    ))
  }
}

cat("Table 2 computed\n")

# Display Table 2
cat("\n=== TABLE 2: EPVs by Discount Rate (Age 60, Year 2025) ===\n\n")

table2_display <- epv_discount[, .(
  Product = product,
  Interest = interest,
  Scenario = scenario,
  Baseline = sprintf("%.3f", EPV_base),
  Climate = sprintf("%.3f", EPV_climate),
  Delta = sprintf("%+.3f", delta),
  `% Change` = sprintf("%+.2f%%", pct_change)
)]

print(table2_display, nrows = 50)

# ---
# 
# ## Summary and Interpretation
# 
# ### Key Findings
# 
# 1. **Climate Impact on Longevity**: 
#    - Under RCP 7.0 (high emissions), annuity EPVs **decrease** because increased mortality reduces expected lifetime
#    - Conversely, life insurance EPVs **increase** because death is more likely to occur (higher payout probability)
# 
# 2. **Age and Year Effects**:
#    - Impacts are larger for older cohorts (higher temperature sensitivity)
#    - Impacts grow stronger for later valuation years (cumulative warming)
# 
# 3. **Scenario Dependence**:
#    - RCP 2.6 (strong mitigation) shows minimal impact
#    - RCP 7.0 (high emissions) shows substantial impacts by mid-century
# 
# 4. **Discount Rate Sensitivity**:
#    - Higher discount rates reduce EPV impacts in absolute terms
#    - Percentage changes remain substantial even at 4% discount rate
# 
# ### Actuarial Implications
# 
# - **Annuity Pricing**: Climate risk may reduce longevity, decreasing liabilities
# - **Life Insurance**: Climate risk increases probability of death, increasing liabilities
# - **Reserves**: Technical provisions should account for climate scenarios in long-term products
# - **Risk Management**: Climate scenarios provide a framework for sensitivity analysis
# 
# ### Limitations
# 
# - This analysis captures **temperature-related mortality only**
# - Does not include air quality, extreme events, disease vectors, etc.
# - Assumes no adaptation (worst-case scenario)
# - Uses ensemble mean temperatures (uncertainty not fully propagated)
# 
# ### Extensions
# 
# The full pipeline in the repository includes:
# - Adaptation scenarios (0%, 50%, 90% heat attenuation)
# - Monte Carlo uncertainty quantification
# - Multiple cities across Europe
# - Additional climate models and scenarios
# ---
# 
# ## Appendix: Save Results
# 
# Save the computed tables for further analysis or reporting.
# Create output directory
if (!dir.exists('notebook_output')) dir.create('notebook_output')

# Save tables
fwrite(epv_age_year, 'notebook_output/epv_table1_age_year.csv')
fwrite(epv_discount, 'notebook_output/epv_table2_discount.csv')

cat("\nResults saved to notebook_output/\n")
cat("  - epv_table1_age_year.csv\n")
cat("  - epv_table2_discount.csv\n")

# ---
# 
# ## Next Steps
# 
# To reproduce the full analysis for other cities:
# 
# 1. **Modify `config.R`** with the desired city parameters:
#    - `city_code`: URAU code from Urban Audit
#    - `nuts3_code`: NUTS 3 region for Eurostat data
# 
# 2. **Run the extraction script**:
#    ```bash
#    Rscript extract_bucharest_data.R
#    ```
# 
# 3. **Adapt this notebook** to load the new city's data
# 
# 4. **For the full pipeline** (with adaptation, uncertainty, etc.):
#    ```bash
#    Rscript compute_cohort_lifetable_simulation.R
#    Rscript compute_cohort_lifetable_financial.R
#    ```
# 
# ---
# 
# *Notebook created: February 2026*  
# *Data source: CMIP6, Eurostat EUROPOP2019, Masselot et al. (2025)*
