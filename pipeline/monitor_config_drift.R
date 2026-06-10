################################################################################
#
# Monitor configuration drift
#
# Ensures the city code mapping remains centralized in config_city_codes.json
# and flags hardcoded city_configs definitions in pipeline/legacy config files.
#
# Run:
#   Rscript pipeline/monitor_config_drift.R
#
################################################################################

library(jsonlite)

cfg <- fromJSON("config_city_codes.json")
if (length(cfg) == 0) stop("config_city_codes.json is empty")

city_names <- names(cfg)
city_codes <- vapply(cfg, function(x) x$city_code, character(1))
nuts3_codes <- vapply(cfg, function(x) x$nuts3_code, character(1))

if (any(is.na(city_codes)) || any(city_codes == "")) {
  stop("Missing city_code values in config_city_codes.json")
}
if (any(is.na(nuts3_codes)) || any(nuts3_codes == "")) {
  stop("Missing nuts3_code values in config_city_codes.json")
}
if (any(duplicated(city_codes))) {
  dup <- unique(city_codes[duplicated(city_codes)])
  stop(sprintf("Duplicate city_code values found: %s", paste(dup, collapse = ", ")))
}

check_no_hardcoded_list <- function(path) {
  txt <- readLines(path, warn = FALSE)
  if (any(grepl("city_configs\\s*<-\\s*list\\(", txt))) {
    stop(sprintf("Hardcoded city_configs list detected in %s", path))
  }
  if (!any(grepl("fromJSON\\(\\\"config_city_codes.json\\\"\\)", txt))) {
    stop(sprintf("Expected JSON-backed config load not found in %s", path))
  }
}

check_no_hardcoded_list("pipeline/config.R")
check_no_hardcoded_list("legacy/config.R")

cat(sprintf("Config drift monitor passed (%d cities, %d unique city codes).\n", length(city_names), length(unique(city_codes))))
