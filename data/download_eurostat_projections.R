#!/usr/bin/env Rscript
################################################################################
# Download Eurostat EUROPOP2019 regional projection datasets and write Excel
# files compatible with data/extract_eurostat_projections.R
#
# Creates two files in `data/`:
#  - proj_19raasmr3__custom_<city>.xlsx  (probability of dying by age/sex)
#  - proj_19rp3__custom_<city>.xlsx     (population by age/sex)
#
################################################################################

args <- commandArgs(trailingOnly = TRUE)

ensure_pkg <- function(pkgs) {
  to_install <- pkgs[!pkgs %in% installed.packages()[,1]]
  if (length(to_install)) {
    install.packages(to_install, repos = "https://cloud.r-project.org")
  }
  invisible(lapply(pkgs, library, character.only = TRUE))
}

ensure_pkg(c("eurostat", "data.table", "tidyr", "openxlsx"))

source("config.R")

# Default Eurostat dataset codes (can be overridden via args)
mort_code <- ifelse(length(args) && grepl("^mort=", args[1]), sub("^mort=", "", args[1]), "proj_19raasmr3")
pop_code  <- ifelse(length(args) > 1 && grepl("^pop=", args[2]), sub("^pop=", "", args[2]), "proj_19rp3")

cat(sprintf("City: %s  (NUTS3: %s)\n", city_name, nuts3_code))
cat(sprintf("Mortality dataset: %s\nPopulation dataset: %s\n", mort_code, pop_code))

library(eurostat)
library(data.table)
library(tidyr)
library(openxlsx)

make_age_label <- function(age_code) {
  # Accept numeric or eurostat style codes like Y_LT1, Y1, Y100+
  if (is.na(age_code) || age_code == "TOTAL") return("Total")
  a <- as.character(age_code)
  if (a %in% c("Y_LT1", "<1", "0")) return("Less than 1 year")
  # Matches Y1, Y2 ... or numeric strings
  m <- regexec("Y_?([0-9]{1,3})$", a)
  r <- regmatches(a, m)
  if (length(r) && length(r[[1]]) >= 2) return(paste0(as.integer(r[[1]][2]), " years"))
  # Matches open-ended 100+ or Y_GE100
  if (grepl("100|GE100|100\\+", a)) return("100 years or over")
  # numeric fallback
  if (!is.na(suppressWarnings(as.numeric(a)))) {
    na <- as.integer(as.numeric(a))
    if (na == 0) return("Less than 1 year")
    if (na >= 100) return("100 years or over")
    return(paste0(na, " years"))
  }
  return(a)
}

download_and_write <- function(dataset, outpath_prefix) {
  cat(sprintf("Fetching dataset %s (region filter: %s) ...\n", dataset, nuts3_code))
  # Try to fetch only the target region (and baseline projection if present) to avoid huge downloads
  dt <- tryCatch({
    # Primary attempt: request only the geo of interest and baseline projection where applicable
    get_eurostat(dataset, filters = list(geo = nuts3_code, projection = "BSL"), time_format = "raw")
  }, error = function(e1) {
    tryCatch({
      # Fallback: request only geo without projection filter
      get_eurostat(dataset, filters = list(geo = nuts3_code), time_format = "raw")
    }, error = function(e2) {
      # Last resort: full dataset
      warning("Filtered fetch failed; falling back to full dataset download for ", dataset)
      get_eurostat(dataset, time_format = "raw")
    })
  })

  setDT(dt)

  # Expect columns: geo, sex, age, year, values (but names may vary)
  # Normalize common column names
  if ("time" %in% names(dt)) setnames(dt, "time", "year")
  if ("TIME_PERIOD" %in% names(dt)) setnames(dt, "TIME_PERIOD", "year")
  if ("values" %in% names(dt)) setnames(dt, "values", "value")
  if ("Value" %in% names(dt)) setnames(dt, "Value", "value")

  if (!all(c("geo", "sex", "age", "year", "value") %in% names(dt))) {
    stop("Dataset did not contain expected columns (geo, sex, age, year, value)")
  }

  # Filter for the target region
  dt_region <- dt[geo == nuts3_code | grepl(nuts3_code, geo, ignore.case = TRUE) | grepl(city_name, geo, ignore.case = TRUE)]
  if (nrow(dt_region) == 0) {
    warning("No rows matched region '", nuts3_code, "' or city '", city_name, "' - writing full dataset subset by geo not matched")
    dt_region <- dt
  }

  # Convert year to integer
  dt_region[, year := as.integer(as.character(year))]

  # Map age codes to age_label
  dt_region[, age_label := sapply(age, make_age_label)]

  years <- sort(unique(dt_region$year))

  write_file <- function(sex_code, sheet_name) {
    subdt <- dt_region[sex == sex_code]
    if (nrow(subdt) == 0) {
      cat(sprintf("  Warning: no rows for sex=%s\n", sex_code))
      # create an empty template with age labels present in other sexes
      ages <- unique(dt_region$age_label)
      tpl <- data.table(geo = nuts3_code, age_label = ages)
    } else {
      tpl <- unique(subdt[, .(geo, age_label)])
    }

    # Pivot to wide: one column per year
    wide <- dcast(merge(tpl, subdt, by = c("geo", "age_label"), all.x = TRUE), geo + age_label ~ year, value.var = "value")

    # Ensure years columns exist (fill NA where missing)
    for (yr in years) if (!as.character(yr) %in% names(wide)) wide[[as.character(yr)]] <- NA_real_

    # Reorder columns as GEO, AGE, (year, flag_year, year2, flag_year2...)
    cols <- c("geo", "age_label")
    for (yr in years) {
      cols <- c(cols, as.character(yr), paste0("flag", yr))
      # create flag column as blank (keeps same interleaved structure as Eurostat xlsx)
      wide[[paste0("flag", yr)]] <- NA_character_
    }
    wide <- wide[, ..cols]

    return(wide)
  }

  male_sheet <- write_file("M", "Sheet 1")
  female_sheet <- write_file("F", "Sheet 2")

  outfile <- sprintf("data/%s__custom_%s.xlsx", dataset, tolower(gsub("[^A-Za-z0-9]+", "_", city_name)))
  cat(sprintf("  Writing %s (male+female sheets) -> %s\n", dataset, outfile))
  write.xlsx(list(`Sheet 1` = male_sheet, `Sheet 2` = female_sheet), file = outfile)
  return(outfile)
}

mort_file <- download_and_write(mort_code, "mort")
pop_file  <- download_and_write(pop_code, "pop")

cat("\nDone. Files written:\n")
cat(" - ", mort_file, "\n")
cat(" - ", pop_file, "\n")

invisible(list(mortality = mort_file, population = pop_file))
