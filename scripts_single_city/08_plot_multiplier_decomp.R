#!/usr/bin/env Rscript
# 08_plot_multiplier_decomp.R
# Plot mortality multiplier decomposition by age for three target years
# Produces a 3-panel figure (2050, 2075, 2099) with multiplier vs age.

library(data.table)
library(ggplot2)

# Load config (city_name, city_name_lower, dir_img, etc.)
source("config.R")

# Find city-prefixed multipliers file (require it)
# Accept filenames like '<city>_mortality_multipliers_*.csv' or '<city>_mortality_multiplier_by_age.csv'
all_files <- list.files("results_csv", full.names = TRUE)
# Accept any CSV that contains 'multiplier' and the city name (robust to filename order/format)
mult_files <- all_files[
  grepl("multiplier", all_files, ignore.case = TRUE) &
    grepl(city_name_lower, all_files, ignore.case = TRUE) &
    grepl("\\.csv$", all_files, ignore.case = TRUE)
]
if (length(mult_files) == 0) {
  stop(sprintf("No mortality multiplier CSV found for '%s' in results_csv/. Expected a file containing 'multiplier' and the city name '%s'. Generate multipliers for this city before plotting.", city_name, city_name_lower))
}

# Read the first matching file
mult <- fread(mult_files[1])

# Expected columns: year, age, multiplier, rcp (or rcp label), adaptation
if (!("year" %in% names(mult)) || !("age" %in% names(mult)) || !("multiplier" %in% names(mult))) {
  stop("Multiplier file missing required columns (year, age, multiplier). Found: ", paste(names(mult), collapse = ", "))
}


# Determine rcp selection
rcp_vals <- character(0)
if ("rcp" %in% names(mult)) {
  rcp_vals <- unique(mult$rcp)
  # Normalize to character and drop NA/empty
  rcp_vals <- rcp_vals[!is.na(rcp_vals) & nzchar(as.character(rcp_vals))]
}

# If file contains no rcp labels, try to infer from config `rcp_labels` or `ssp` column
if (length(rcp_vals) == 0) {
  if (exists("rcp_labels")) {
    rcp_vals <- unname(rcp_labels)
  } else if ("ssp" %in% names(mult)) {
    svals <- unique(mult$ssp)
    svals <- svals[!is.na(svals)]
    if (length(svals) > 0 && exists("rcp_labels")) {
      # map ssp codes to labels using rcp_labels if available
      rcp_vals <- unname(rcp_labels[as.character(svals)])
      rcp_vals <- rcp_vals[!is.na(rcp_vals)]
    }
  }
}

# Prefer config variable 'rcp' if set; otherwise prefer '7.0' or first available
selected_rcp <- if (exists("rcp") && !is.null(rcp) && nchar(rcp) > 0) rcp else NA_character_
if (is.na(selected_rcp)) {
  if (length(rcp_vals) > 0 && any(grepl("7.0|7_0|rcp70|RCP 7", rcp_vals, ignore.case = TRUE))) {
    selected_rcp <- rcp_vals[grepl("7.0|7_0|rcp70|RCP 7", rcp_vals, ignore.case = TRUE)][1]
  } else if (length(rcp_vals) > 0) {
    selected_rcp <- rcp_vals[1]
  } else {
    selected_rcp <- NA_character_
  }
}

if (is.na(selected_rcp)) stop("No RCP labels found in multiplier file; cannot select scenario.")

cat(sprintf("Using multipliers from %s (file: %s) and RCP: %s\n", city_name, basename(mult_files[1]), selected_rcp))

# Use default adaptation label (first in config) if available
adapt_label <- if (exists("adaptation_labels") && length(adaptation_labels) >= 1) adaptation_labels[1] else NA_character_

# Filter for chosen scenario/adaptation
mult_sub <- copy(mult)
if ("rcp" %in% names(mult_sub)) mult_sub <- mult_sub[rcp == selected_rcp]
if (!is.na(adapt_label) && "adaptation" %in% names(mult_sub)) mult_sub <- mult_sub[adaptation == adapt_label]

# Target years to plot
target_years <- c(2050L, 2075L, 2099L)

# Prepare data: for each target year, get multiplier by age; if missing keep NA
ages <- sort(unique(mult_sub$age))
plot_dt <- data.table()
for (y in target_years) {
  tmp <- mult_sub[year == y, .(age, multiplier)]
  if (nrow(tmp) == 0) {
    # try to get last available multiplier for each age up to target year
    tmp2 <- mult_sub[year <= y, .SD[which.max(year)], by = age, .SDcols = c("year","multiplier")]
    if (nrow(tmp2) == 0) {
      warning(sprintf("No multiplier rows found for year %d (RCP=%s). Will plot NA for that panel.", y, selected_rcp))
      tmp <- data.table(age = ages, multiplier = NA_real_)
    } else {
      setnames(tmp2, "multiplier", "multiplier")
      tmp <- tmp2[, .(age, multiplier)]
    }
  }
  # ensure full age coverage
  full <- data.table(age = ages)
  tmp <- merge(full, tmp, by = "age", all.x = TRUE)
  tmp[, year := y]
  plot_dt <- rbind(plot_dt, tmp)
}

if (nrow(plot_dt) == 0) stop("No data to plot after filtering multipliers.")

# Basic check for NA coverage
na_info <- plot_dt[, .(na_count = sum(is.na(multiplier)), total = .N), by = year]
print(na_info)

# Plot: three panels in a row with common Y range and x starting at age 20
plot_dt[, year_f := factor(year, levels = target_years)]

# compute global y limits (exclude NA)
mult_vals <- plot_dt$multiplier[!is.na(plot_dt$multiplier)]
if (length(mult_vals) == 0) {
  y_min <- 0
  y_max <- 2
} else {
  y_rng <- range(mult_vals, na.rm = TRUE)
  pad <- (y_rng[2] - y_rng[1]) * 0.08
  if (pad == 0) pad <- y_rng[2] * 0.05
  y_min <- y_rng[1] - pad
  y_max <- y_rng[2] + pad
}

# compute x limits starting at age 20
max_age <- max(plot_dt$age, na.rm = TRUE)
min_age <- 20

p <- ggplot(plot_dt, aes(x = age, y = multiplier)) +
  geom_line(color = "#2c7fb8", size = 0.9, na.rm = TRUE) +
  geom_point(size = 1, color = "#2c7fb8", na.rm = TRUE) +
  facet_wrap(~ year_f, nrow = 1, scales = "fixed") +
  labs(x = "Age", y = "Mortality multiplier",
       title = sprintf("Mortality multiplier by age — %s — RCP: %s", city_name, selected_rcp),
       subtitle = "Target years: 2050, 2075, 2099") +
  theme_minimal(base_size = 12) +
  theme(strip.background = element_rect(fill = "#f0f0f0", color = NA),
        strip.text = element_text(face = "bold")) +
  scale_x_continuous(limits = c(min_age, max_age)) +
  coord_cartesian(ylim = c(y_min, y_max))

# Save outputs
out_png <- file.path(dir_img, sprintf("multiplier_decomp_%s.png", city_name_lower))
out_pdf <- file.path(dir_img, sprintf("multiplier_decomp_%s.pdf", city_name_lower))
ggsave(out_png, p, width = 12, height = 4, dpi = 300)
ggsave(out_pdf, p, width = 12, height = 4, device = cairo_pdf)

cat(sprintf("Saved: %s\n", out_png))
cat(sprintf("Saved: %s\n", out_pdf))

invisible(NULL)
