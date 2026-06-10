################################################################################
#
# Multiplier Comparison Heatmaps
#
# SSP scenario comparison and temporal evolution of mortality multipliers:
#
#   Fig 1 — Heatmap: age (y) × year (x) per city, fill = multiplier, facet SSP
#   Fig 2 — SSP comparison dot/line: multiplier at age 65 for all cities,
#            three scenarios side-by-side at 2050 / 2075 / 2099
#   Fig 3 — Temporal ribbon: multiplier evolution 2020–2099 with uncertainty
#            (GCM envelope), three RCPs overlaid, age 65–74
#
# Inputs:
#   results_csv/mortality_multipliers_<CITYID>_cohort_all.csv
#   results_csv/multiplier_ts_country.csv           (for GCM ribbons)
#
# Output: plots/multiplier_heatmap_*.{pdf,png}
#
# Run:
#   Rscript pipeline/plot_multiplier_heatmaps.R
#
################################################################################

library(data.table)
library(jsonlite)
library(ggplot2)
library(patchwork)
library(scales)

# ── Palette (IE SciTech) ─────────────────────────────────────────────────────

CLR_HIGH  <- "#E41A1C"
CLR_MID   <- "#F7F7F7"
CLR_LOW   <- "#2A5C8A"
CLR_SAFE  <- "#4DAF4A"

ssp_palette <- c(
  "RCP 2.6" = "#2A5C8A",
  "RCP 4.5" = "#F0A500",
  "RCP 7.0" = "#E41A1C"
)

ssp_fills <- c(
  "RCP 2.6" = "#BDD7EE",
  "RCP 4.5" = "#FDE5A0",
  "RCP 7.0" = "#FBBDBD"
)

ssp_labels_map <- c("1" = "RCP 2.6", "2" = "RCP 4.5", "3" = "RCP 7.0")

theme_clean <- function(base_size = 11) {
  theme_minimal(base_size = base_size) +
    theme(
      plot.title       = element_text(face = "bold", size = base_size * 1.2),
      plot.subtitle    = element_text(size = base_size * 0.9, color = "#444444"),
      plot.caption     = element_text(size = base_size * 0.72, color = "#666666", hjust = 0),
      axis.title       = element_text(face = "bold", size = base_size * 0.88),
      legend.position  = "bottom",
      legend.title     = element_text(face = "bold", size = base_size * 0.85),
      panel.grid.minor = element_blank(),
      plot.background  = element_rect(fill = "white", color = NA)
    )
}

save_fig <- function(p, name, w = 12, h = 7) {
  if (!dir.exists("plots")) dir.create("plots")
  ggsave(file.path("plots", paste0(name, ".pdf")), p, width = w, height = h, device = cairo_pdf)
  ggsave(file.path("plots", paste0(name, ".png")), p, width = w, height = h, dpi = 300, bg = "white")
  cat(sprintf("  Saved: %s (.pdf + .png)\n", name))
}

# ── Load cohort multipliers for all cities ───────────────────────────────────

cat("Loading cohort multiplier files...\n")

city_cfg    <- fromJSON("config_city_codes.json")
city_labels <- fread("data/city_results.csv")[, .(URAU_CODE, LABEL)] |> unique()

mult_all <- list()
for (city_name in names(city_cfg)) {
  city_code <- city_cfg[[city_name]]$city_code
  f <- sprintf("results_csv/mortality_multipliers_%s_cohort_all.csv", city_code)
  if (!file.exists(f)) next
  dt <- fread(f)
  dt[, URAU_CODE := city_code]
  mult_all[[city_code]] <- dt
}

if (length(mult_all) == 0) {
  stop(paste(
    "No cohort multiplier files found.",
    "Run: Rscript pipeline/run_cities.R --city Bucharest"
  ))
}

mult <- rbindlist(mult_all, use.names = TRUE, fill = TRUE)
mult <- merge(mult, city_labels, by = "URAU_CODE", all.x = TRUE)
mult[, rcp := ssp_labels_map[ssp]]

cat(sprintf("  Loaded: %d rows, %d cities, %d SSPs\n",
            nrow(mult), uniqueN(mult$URAU_CODE), uniqueN(mult$ssp)))

# ── Fig 1: Age × Year heatmap per city, faceted by SSP ──────────────────────

cat("\nFig 1: Age × Year multiplier heatmap...\n")

hm_data <- mult[adaptation == "0%" & age >= 40 & age <= 100]

# Symmetric diverging limit around 1
all_vals  <- hm_data$multiplier
mult_dev  <- max(abs(all_vals - 1), na.rm = TRUE)
mult_dev  <- ceiling(mult_dev * 20) / 20    # round up to nearest 0.05

if (uniqueN(hm_data$URAU_CODE) > 0) {
  p1 <- ggplot(hm_data, aes(x = year, y = age, fill = multiplier)) +
    geom_tile() +
    facet_grid(rows = vars(LABEL), cols = vars(rcp)) +
    scale_fill_gradient2(
      low      = CLR_LOW,
      mid      = CLR_MID,
      high     = CLR_HIGH,
      midpoint = 1,
      limits   = c(1 - mult_dev, 1 + mult_dev),
      name     = "Mortality multiplier",
      labels   = label_number(accuracy = 0.01),
      guide    = guide_colorbar(
        barwidth       = unit(8, "cm"),
        barheight      = unit(0.4, "cm"),
        title.position = "top",
        title.hjust    = 0.5
      )
    ) +
    scale_x_continuous(breaks = seq(2020, 2100, 20)) +
    scale_y_continuous(breaks = seq(40, 100, 10)) +
    labs(
      title    = "Mortality Multiplier Evolution — Age × Year",
      subtitle = "Adaptation 0% | All SSP scenarios",
      x = "Year", y = "Age",
      caption  = paste0(
        "Multiplier = climate-adjusted avg RR / 1990-2019 baseline avg RR.\n",
        ">1 = increased mortality risk relative to baseline."
      )
    ) +
    theme_clean() +
    theme(panel.grid = element_blank(),
          axis.text.x = element_text(angle = 30, hjust = 1))

  h <- max(7, uniqueN(hm_data$URAU_CODE) * 2.5)
  save_fig(p1, "multiplier_heatmap_age_year_ssp", w = 14, h = h)
}

# ── Fig 2: SSP comparison at target years — all cities ───────────────────────

cat("\nFig 2: SSP comparison across cities at target years...\n")

target_years_plt <- c(2050, 2075, 2099)
focus_age <- 65

dot_data <- mult[
  adaptation == "0%" & age == focus_age & year %in% target_years_plt
][, .(multiplier = mean(multiplier, na.rm = TRUE)),
  by = .(URAU_CODE, LABEL, rcp, year)]

dot_data[, year_label := factor(year)]
dot_data[, rcp := factor(rcp, levels = c("RCP 2.6", "RCP 4.5", "RCP 7.0"))]

if (nrow(dot_data) > 0) {
  p2 <- ggplot(dot_data, aes(x = reorder(LABEL, multiplier),
                              y = multiplier, color = rcp, group = rcp)) +
    geom_hline(yintercept = 1, linetype = "dashed", color = "grey60", linewidth = 0.5) +
    geom_line(linewidth = 0.6, alpha = 0.7) +
    geom_point(size = 3) +
    facet_wrap(~year_label, ncol = 3) +
    scale_color_manual(values = ssp_palette, name = "Scenario") +
    scale_y_continuous(labels = label_number(accuracy = 0.01)) +
    labs(
      title    = sprintf("Mortality Multiplier by City and Scenario (Age %d)", focus_age),
      subtitle = "Adaptation 0% | Target years 2050, 2075, 2099",
      x = NULL, y = "Mortality multiplier",
      caption  = "Multiplier >1 = higher mortality risk than 1990–2019 baseline."
    ) +
    coord_flip() +
    theme_clean()

  save_fig(p2, "multiplier_ssp_comparison_cities", w = 14, h = max(5, uniqueN(dot_data$URAU_CODE) * 0.7 + 3))
}

# ── Fig 3: Temporal ribbon with adaptation comparison ────────────────────────

cat("\nFig 3: Temporal ribbon with adaptation comparison...\n")

ribbon_data <- mult[
  age == focus_age & rcp == "RCP 7.0",
  .(median    = median(multiplier, na.rm = TRUE),
    q10       = quantile(multiplier, 0.10, na.rm = TRUE),
    q90       = quantile(multiplier, 0.90, na.rm = TRUE)),
  by = .(URAU_CODE, LABEL, adaptation, year)
]

if (nrow(ribbon_data) > 0) {
  adaptation_palette <- c("0%"  = CLR_HIGH, "50%" = "#F0A500", "90%" = CLR_SAFE)

  p3 <- ggplot(ribbon_data,
               aes(x = year, fill = adaptation, color = adaptation)) +
    geom_ribbon(aes(ymin = q10, ymax = q90), alpha = 0.15, color = NA) +
    geom_line(aes(y = median), linewidth = 0.9) +
    geom_hline(yintercept = 1, linetype = "dashed", color = "grey50", linewidth = 0.4) +
    facet_wrap(~LABEL, scales = "free_y") +
    scale_color_manual(values = adaptation_palette, name = "Adaptation") +
    scale_fill_manual(values  = adaptation_palette, name = "Adaptation") +
    scale_x_continuous(breaks = seq(2020, 2100, 20)) +
    labs(
      title    = sprintf("Multiplier Temporal Evolution by Adaptation Level (Age %d)", focus_age),
      subtitle = "RCP 7.0 (SSP3) | Ribbon = 10th–90th percentile across adaptation × year uncertainty",
      x = "Year", y = "Mortality multiplier",
      caption  = "0% adaptation = no heat-risk reduction; 90% = near-complete heat risk attenuation by 2100."
    ) +
    theme_clean()

  save_fig(p3, "multiplier_temporal_ribbon_adaptation",
           w = 14, h = max(6, uniqueN(ribbon_data$URAU_CODE) * 2))
}

# ── Fig 4: Country-level time-series ribbons (if available) ─────────────────

ts_file <- "results_csv/multiplier_ts_country.csv"
if (file.exists(ts_file)) {
  cat("\nFig 4: Country-level GCM ribbons...\n")
  ts_dt <- fread(ts_file)
  ts_dt[, rcp_label := ssp_labels_map[ssp]]

  ts_summary <- ts_dt[, .(
    median = median(multiplier),
    q10    = quantile(multiplier, 0.10),
    q90    = quantile(multiplier, 0.90)
  ), by = .(country_code, rcp_label, year)]

  focus_countries <- c("RO", "IT", "FI", "AT", "DE")
  ts_focus <- ts_summary[country_code %in% focus_countries]

  if (nrow(ts_focus) > 0) {
    ts_focus[, rcp_label := factor(rcp_label, levels = c("RCP 2.6", "RCP 4.5", "RCP 7.0"))]

    p4 <- ggplot(ts_focus, aes(x = year, fill = rcp_label, color = rcp_label)) +
      geom_ribbon(aes(ymin = q10, ymax = q90), alpha = 0.15, color = NA) +
      geom_line(aes(y = median), linewidth = 0.8) +
      geom_hline(yintercept = 1, linetype = "dashed", color = "grey50", linewidth = 0.4) +
      facet_wrap(~country_code, ncol = 3) +
      scale_color_manual(values = ssp_palette, name = "Scenario") +
      scale_fill_manual(values  = ssp_fills,   name = "Scenario") +
      scale_x_continuous(breaks = seq(2020, 2100, 20)) +
      labs(
        title    = "Country-Level Mortality Multiplier — GCM Ensemble Ribbons",
        subtitle = "Age group 65–74 | 1990–2019 baseline | All SSP scenarios",
        x = "Year", y = "Mortality multiplier",
        caption  = paste0(
          "Solid line = GCM ensemble median; ribbon = 10th–90th percentile.\n",
          "Country ERF: population-weighted average of city ERFs (rigorous basis method)."
        )
      ) +
      theme_clean()

    save_fig(p4, "multiplier_country_gcm_ribbons", w = 14, h = 9)
  }
}

cat("\nMultiplier heatmap plots complete.\n")
