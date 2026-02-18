################################################################################
#
# Extract Eurostat EUROPOP2019 Regional Projections
#
# This script extracts mortality rates (qx) and populations from Eurostat
# EUROPOP2019 regional projections and computes sex-combined mortality rates
# for use in cohort life table calculations.
#
# The city is configured via config.R (nuts3_code and city_name).
#
# Input files:
#   - proj_19raasmr3__custom_*.xlsx: Probability of dying by age, sex, NUTS 3
#   - proj_19rp3__custom_*.xlsx: Population by age, sex, NUTS 3
#
# Output:
#   - <city>_mortality_projections.csv: Combined qx by age and year
#
################################################################################

library(readxl)
library(data.table)
library(tidyr)

source("config.R")

#------------------------------------------------------------------------------
# Helper function to read and reshape Eurostat xlsx
#------------------------------------------------------------------------------

read_eurostat_xlsx <- function(filepath, sheet, skip_rows = 9) {
  # Read sheet without assuming a fixed skip and detect header row
  raw_all <- read_excel(filepath, sheet = sheet, col_names = FALSE)

  # Locate a header row containing 'GEO' in first col or 'AGE' in second col
  header_row <- NA_integer_
  max_check <- min(nrow(raw_all), skip_rows + 10)
  for (i in seq_len(max_check)) {
    v1 <- as.character(raw_all[[1]][i])
    v2 <- as.character(raw_all[[2]][i])
    if (!is.na(v1) && grepl("GEO", v1, ignore.case = TRUE)) { header_row <- i; break }
    if (!is.na(v2) && grepl("AGE", v2, ignore.case = TRUE)) { header_row <- i; break }
  }
  if (is.na(header_row)) header_row <- skip_rows

  # Use detected header row as column names; data starts after that row
  header_vals <- as.character(unlist(raw_all[header_row, ]))
  data_rows <- raw_all[(header_row + 1):nrow(raw_all), , drop = FALSE]
  names(data_rows) <- make.names(header_vals, unique = TRUE)
  raw <- data_rows

  # Normalize first two column names
  if (ncol(raw) >= 2) names(raw)[1:2] <- c("geo", "age_label")
  raw <- raw[!is.na(raw$geo) & raw$geo != "GEO (Labels)", , drop = FALSE]

  # Identify year columns by name (4-digit) or by trying to coerce column names
  cols <- names(raw)
  year_idx <- grep("^[0-9]{4}$", cols)
  if (length(year_idx) == 0) {
    # attempt to coerce any column names that look numeric to years
    coerced <- suppressWarnings(as.integer(gsub("[^0-9]", "", cols)))
    year_idx <- which(!is.na(coerced) & coerced > 1900 & coerced < 3000)
    if (length(year_idx) > 0) {
      # If multiple columns map to the same year, collapse them (take first non-NA)
      uniq_years <- unique(coerced[year_idx])
      for (uy in uniq_years) {
        pos <- which(coerced == uy)
        pos <- pos[pos %in% year_idx]
        if (length(pos) > 1) {
          # collapse into first position: take first non-NA or mean
          cols_to_merge <- raw[, pos, drop = FALSE]
          # prefer numeric coercion
          merged <- apply(cols_to_merge, 1, function(r) {
            nums <- suppressWarnings(as.numeric(r))
            nums <- nums[!is.na(nums)]
            if (length(nums) == 0) return(NA_real_)
            return(nums[1])
          })
          raw[[pos[1]]] <- merged
          # remove the other duplicate columns
          raw <- raw[, -pos[-1], drop = FALSE]
          # adjust coerced and year_idx to reflect removed columns
          cols <- names(raw)
          coerced <- suppressWarnings(as.integer(gsub("[^0-9]", "", cols)))
          year_idx <- which(!is.na(coerced) & coerced > 1900 & coerced < 3000)
        }
      }
      # finally assign year names
      names(raw)[year_idx] <- as.character(coerced[year_idx])
    }
  }

  # If still none, try infer from first data row (some sheets store years in a row)
  if (length(year_idx) == 0 && nrow(raw) > 0) {
    first_row <- raw[1, -c(1,2), drop = FALSE]
    inferred <- sapply(first_row, function(x) {
      xi <- suppressWarnings(as.integer(as.character(x)))
      if (!is.na(xi) && xi > 1900 && xi < 3000) return(xi)
      return(NA_integer_)
    })
    yr_positions <- which(!is.na(inferred))
    if (length(yr_positions) > 0) {
      names(raw)[yr_positions + 2] <- as.character(inferred[yr_positions])
      raw <- raw[-1, , drop = FALSE]
      cols <- names(raw)
      year_idx <- grep("^[0-9]{4}$", cols)
    }
  }

  # Keep geo, age_label and any identified year columns
  keep <- c(1, 2, year_idx)
  raw <- raw[, keep, drop = FALSE]

  # Convert to data.table and melt
  dt <- as.data.table(raw)
  year_cols <- names(dt)[-(1:2)]
  if (length(year_cols) == 0) return(data.table())
  dt_long <- melt(dt,
                  id.vars = c("geo", "age_label"),
                  measure.vars = year_cols,
                  variable.name = "year",
                  value.name = "value")

  # Convert year and value safely
  dt_long$year <- as.integer(as.character(dt_long$year))
  dt_long$value <- as.numeric(dt_long$value)

  # Parse age from label
  dt_long[, age := parse_age(age_label)]

  return(dt_long[!is.na(value)])
}

#------------------------------------------------------------------------------
# Parse age from Eurostat age labels
#------------------------------------------------------------------------------

parse_age <- function(age_label) {
  age <- rep(NA_integer_, length(age_label))
  
  # "Less than 1 year" -> 0
  age[grepl("Less than 1|Under 1", age_label, ignore.case = TRUE)] <- 0L
  
  # "Total" -> NA (skip)
  age[grepl("^Total$", age_label, ignore.case = TRUE)] <- NA_integer_
  
  # "X years" or "X year" -> X
  nums <- gsub("\\s*(years?|year).*", "", age_label)
  nums <- gsub("[^0-9]", "", nums)
  idx <- !is.na(as.integer(nums)) & is.na(age)
  age[idx] <- as.integer(nums[idx])
  
  # Handle Eurostat short codes like "Y1", "Y0" etc.
  ycode_idx <- grepl("^Y[0-9]+$", age_label)
  if (any(ycode_idx)) {
    age[ycode_idx] <- as.integer(sub("^Y", "", age_label[ycode_idx]))
  }
  # "100 years or over" or "100+" -> 100
  age[grepl("100.*over|100\\+", age_label, ignore.case = TRUE)] <- 100L
  
  return(age)
}

#------------------------------------------------------------------------------
# Main extraction
#------------------------------------------------------------------------------

cat(sprintf("Extracting Eurostat EUROPOP2019 projections for %s...\n\n", city_name))

# Find the files (prefer per-city filenames created by the downloader)
slug_city <- tolower(gsub("[^A-Za-z0-9]+", "_", city_name))
mort_pattern_city <- sprintf("proj_19raasmr3__custom_%s\\.xlsx$", slug_city)
pop_pattern_city  <- sprintf("proj_19rp3__custom_%s\\.xlsx$", slug_city)

mort_file <- list.files("data", pattern = mort_pattern_city, full.names = TRUE)[1]
pop_file  <- list.files("data", pattern = pop_pattern_city, full.names = TRUE)[1]

# If files not found, fall back to generic patterns
if (is.na(mort_file) || is.na(pop_file)) {
  if (is.na(mort_file)) {
    mort_file <- list.files("data", pattern = "proj_19raasmr3.*\\.xlsx$", full.names = TRUE)[1]
  }
  if (is.na(pop_file)) {
    pop_file <- list.files("data", pattern = "proj_19rp3.*\\.xlsx$", full.names = TRUE)[1]
  }
}

# If still missing, try to run the downloader script and re-discover files
if (is.na(mort_file) || is.na(pop_file)) {
  cat("One or more Eurostat Excel files missing; attempting to download via data/download_eurostat_projections.R\n")
  dl_script <- file.path("data", "download_eurostat_projections.R")
  if (file.exists(dl_script)) {
    out <- tryCatch(
      system2("Rscript", args = c(dl_script), stdout = TRUE, stderr = TRUE),
      error = function(e) e
    )
    if (inherits(out, "error")) {
      warning("Failed to run downloader: ", out$message)
    } else {
      cat(paste(out, collapse = "\n"), "\n")
    }
    # rediscover
    mort_file <- list.files("data", pattern = mort_pattern_city, full.names = TRUE)[1]
    pop_file  <- list.files("data", pattern = pop_pattern_city, full.names = TRUE)[1]
    if (is.na(mort_file)) mort_file <- list.files("data", pattern = "proj_19raasmr3.*\\.xlsx$", full.names = TRUE)[1]
    if (is.na(pop_file))  pop_file  <- list.files("data", pattern = "proj_19rp3.*\\.xlsx$", full.names = TRUE)[1]
  } else {
    stop("Downloader script data/download_eurostat_projections.R not found; cannot obtain required files")
  }
}

cat("Mortality file:", mort_file, "\n")
cat("Population file:", pop_file, "\n\n")

#------------------------------------------------------------------------------
# Read mortality data (qx)
#------------------------------------------------------------------------------

cat("Reading mortality data...\n")

# Males (Sheet 1)
qx_male <- read_eurostat_xlsx(mort_file, sheet = "Sheet 1")
qx_male[, sex := "M"]
cat(sprintf("  Males: %d records\n", nrow(qx_male)))

# Females (Sheet 2)
qx_female <- read_eurostat_xlsx(mort_file, sheet = "Sheet 2")
qx_female[, sex := "F"]
cat(sprintf("  Females: %d records\n", nrow(qx_female)))

# Combine
qx_all <- rbind(qx_male, qx_female)
setnames(qx_all, "value", "qx")

# Debug: show sample geo values present in mortality dataset
cat("  Sample mortality geo values:", paste(head(unique(qx_all$geo), 20), collapse = ", "), "\n")

# Filter for target city/region: prefer nuts3_code, fall back to city_name
qx_all <- qx_all[grepl(nuts3_code, geo, ignore.case = TRUE) | geo == nuts3_code]
if (nrow(qx_all) == 0) {
  qx_all <- qx_all[grepl(city_name, geo, ignore.case = TRUE)]
}
cat(sprintf("  %s records (after filtering): %d\n", city_name, nrow(qx_all)))

#------------------------------------------------------------------------------
# Read population data
#------------------------------------------------------------------------------

cat("\nReading population data...\n")

# Males (Sheet 1)
pop_male <- read_eurostat_xlsx(pop_file, sheet = "Sheet 1")
pop_male[, sex := "M"]
cat(sprintf("  Males: %d records\n", nrow(pop_male)))

# Females (Sheet 2)
pop_female <- read_eurostat_xlsx(pop_file, sheet = "Sheet 2")
pop_female[, sex := "F"]
cat(sprintf("  Females: %d records\n", nrow(pop_female)))

# Combine
pop_all <- rbind(pop_male, pop_female)
setnames(pop_all, "value", "pop")

# Filter for target city/region: prefer nuts3_code, fall back to city_name
pop_all <- pop_all[grepl(nuts3_code, geo, ignore.case = TRUE) | geo == nuts3_code]
if (nrow(pop_all) == 0) {
  pop_all <- pop_all[grepl(city_name, geo, ignore.case = TRUE)]
}
cat(sprintf("  %s records (after filtering): %d\n", city_name, nrow(pop_all)))

# Debug: sample population geo values
cat("  Sample population geo values:", paste(head(unique(pop_all$geo), 50), collapse = ", "), "\n")

# Debug: check for duplicate (age,year,sex) rows
dup_counts <- pop_all[, .N, by = .(age, year, sex)]
dups <- dup_counts[N > 1]
if (nrow(dups) > 0) {
  cat(sprintf("  Warning: %d (age,year,sex) groups have >1 rows (possible duplicates)\n", nrow(dups)))
  print(head(dups, 10))
}
cat("  Sample pop rows for age 0, year 2019 (male):\n")
print(head(pop_all[age == 0 & year == 2019 & sex == "M"][, .(geo, age, year, sex, pop)], 10))
cat("  Sample pop rows for age 0, year 2019 (female):\n")
print(head(pop_all[age == 0 & year == 2019 & sex == "F"][, .(geo, age, year, sex, pop)], 10))
# Debug: sample population geo values
cat("  Sample population geo values:", paste(head(unique(pop_all$geo), 50), collapse = ", "), "\n")

#------------------------------------------------------------------------------
# Merge mortality and population
#------------------------------------------------------------------------------

cat("\nMerging mortality and population data...\n")

# Aggregate in case multiple geo rows matched the filter (avoid cartesian joins)
qx_agg <- qx_all[, .(qx = mean(qx, na.rm = TRUE)), by = .(age, year, sex)]
pop_agg <- pop_all[, .(pop = sum(pop, na.rm = TRUE)), by = .(age, year, sex)]

# Merge on age, year, sex
merged <- merge(qx_agg, pop_agg, by = c("age", "year", "sex"), all.x = TRUE)

cat(sprintf("  Merged records: %d\n", nrow(merged)))

# Check for missing populations (use equal weighting if missing)
missing_pop <- sum(is.na(merged$pop))
if (missing_pop > 0) {
  cat(sprintf("  Warning: %d records with missing population - using equal weights\n", missing_pop))
  merged[is.na(pop), pop := 1]
}

#------------------------------------------------------------------------------
# Compute sex-combined mortality rates
#------------------------------------------------------------------------------

cat("\nComputing sex-combined mortality rates...\n")

# qx_combined = (qx_M * pop_M + qx_F * pop_F) / (pop_M + pop_F)
combined <- merged[, .(
  qx = sum(qx * pop) / sum(pop),
  pop_total = sum(pop),
  pop_male = sum(pop[sex == "M"]),
  pop_female = sum(pop[sex == "F"]),
  qx_male = qx[sex == "M"][1],
  qx_female = qx[sex == "F"][1]
), by = .(age, year)]

# Sort by age and year
setorder(combined, year, age)

cat(sprintf("  Combined records: %d\n", nrow(combined)))
if (nrow(combined) == 0) {
  stop("No combined mortality records produced after merging — check source Excel files and region filters")
}
cat(sprintf("  Age range: %d to %d\n", min(combined$age, na.rm = TRUE), max(combined$age, na.rm = TRUE)))
cat(sprintf("  Year range: %d to %d\n", min(combined$year), max(combined$year)))

#------------------------------------------------------------------------------
# Convert to central death rate (mx) and add actuarial columns
#------------------------------------------------------------------------------

cat("\nAdding actuarial columns...\n")

# ax: fraction of year lived by those who die
combined[, ax := ifelse(age == 0, 0.1, 0.5)]

# Convert qx to mx: mx = qx / (1 - (1-ax)*qx)
# This is the inverse of: qx = mx / (1 + (1-ax)*mx)
combined[, mx := qx / (1 - (1 - ax) * qx)]

# Cap extreme values
combined[mx > 1, mx := 1]
combined[qx > 1, qx := 1]

#------------------------------------------------------------------------------
# Summary statistics
#------------------------------------------------------------------------------

cat("\n--- Summary Statistics ---\n")

# Sample years
for (yr in c(2023, 2050, 2099)) {
  yr_data <- combined[year == yr & age %in% c(20, 40, 60, 80)]
  if (nrow(yr_data) > 0) {
    cat(sprintf("\nYear %d (selected ages):\n", yr))
    print(yr_data[, .(age, qx = round(qx, 6), mx = round(mx, 6), pop_total)])
  }
}

# Life expectancy check at age 0 for 2023
if (2023 %in% combined$year) {
  lt_2023 <- combined[year == 2023][order(age)]
  # Simple life expectancy calculation
  lx <- 100000
  Lx_sum <- 0
  for (i in 1:nrow(lt_2023)) {
    qx_i <- lt_2023$qx[i]
    ax_i <- lt_2023$ax[i]
    dx <- lx * qx_i
    Lx <- lx - (1 - ax_i) * dx
    Lx_sum <- Lx_sum + Lx
    lx <- lx - dx
  }
  e0 <- Lx_sum / 100000
  cat(sprintf("\nEstimated life expectancy at birth (2023): %.2f years\n", e0))
}

#------------------------------------------------------------------------------
# Save output
#------------------------------------------------------------------------------

cat("\nSaving results...\n")

# Full dataset
output_file <- sprintf("data/%s_mortality_projections.csv", tolower(city_name))
fwrite(combined, output_file)
cat(sprintf("  Saved: %s (%d rows)\n", output_file, nrow(combined)))

# Also save sex-specific for reference
by_sex_file <- sprintf("data/%s_mortality_projections_by_sex.csv", tolower(city_name))
fwrite(merged, by_sex_file)
cat(sprintf("  Saved: %s\n", by_sex_file))

cat("\nDone!\n")
