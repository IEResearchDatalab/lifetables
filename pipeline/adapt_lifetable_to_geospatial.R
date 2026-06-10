################################################################################
#
# Adapter: Cohort life-table outputs -> geospatial map-ready dataset
#
# Converts city life-table outputs into a single table keyed by
# URAU_CODE, year, rcp, adaptation, with map geometry metadata.
#
# Inputs:
#   - results_csv/cohort_lifetable_climate_<city>.csv
#   - config_city_codes.json
#   - data/city_results.csv (for LABEL, lat, lon, country metadata)
#
# Output:
#   - results_csv/geospatial_lifetable_adapter.csv
#
# Run:
#   Rscript pipeline/adapt_lifetable_to_geospatial.R
#
################################################################################

library(data.table)
library(jsonlite)

out_dir <- "results_csv"
if (!dir.exists(out_dir)) dir.create(out_dir, recursive = TRUE)

city_cfg <- fromJSON("config_city_codes.json")
city_names <- names(city_cfg)

city_meta <- fread("data/city_results.csv")[
  , .(URAU_CODE, LABEL, lat, lon, CNTR_CODE, cntr_name)
] |> unique()

adapter_list <- list()

for (city_name in city_names) {
  city_lower <- tolower(city_name)
  city_code <- city_cfg[[city_name]]$city_code

  lt_file <- sprintf("results_csv/cohort_lifetable_climate_%s.csv", city_lower)
  if (!file.exists(lt_file)) next

  dt <- fread(lt_file)
  if (!all(c("year", "rcp", "adaptation", "mx_base", "mx_clim", "qx_base", "qx_clim", "dx_base", "dx_clim", "multiplier") %in% names(dt))) {
    warning(sprintf("Skipping %s due to missing required columns", lt_file))
    next
  }

  # Aggregate to map-friendly yearly metrics per scenario.
  agg <- dt[, .(
    excess_deaths = sum(dx_clim - dx_base, na.rm = TRUE),
    mortality_ratio_mean = mean(mx_clim / pmax(mx_base, 1e-12), na.rm = TRUE),
    qx_ratio_mean = mean(qx_clim / pmax(qx_base, 1e-12), na.rm = TRUE),
    multiplier_mean = mean(multiplier, na.rm = TRUE),
    multiplier_p90 = as.numeric(quantile(multiplier, 0.9, na.rm = TRUE))
  ), by = .(year, rcp, adaptation)]

  agg[, `:=`(
    city_name = city_name,
    URAU_CODE = city_code
  )]

  adapter_list[[length(adapter_list) + 1]] <- agg
}

if (length(adapter_list) == 0) {
  stop("No cohort_lifetable_climate_<city>.csv files found to adapt")
}

adapter <- rbindlist(adapter_list, use.names = TRUE, fill = TRUE)
adapter <- merge(adapter, city_meta, by = "URAU_CODE", all.x = TRUE)

setcolorder(adapter, c(
  "URAU_CODE", "city_name", "LABEL", "CNTR_CODE", "cntr_name", "lat", "lon",
  "year", "rcp", "adaptation",
  "excess_deaths", "multiplier_mean", "multiplier_p90",
  "mortality_ratio_mean", "qx_ratio_mean"
))

setorder(adapter, URAU_CODE, rcp, adaptation, year)

out_file <- file.path(out_dir, "geospatial_lifetable_adapter.csv")
fwrite(adapter, out_file)
cat(sprintf("Saved: %s (%d rows)\n", out_file, nrow(adapter)))
