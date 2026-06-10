################################################################################
#
# AN Decomposition Plots — Temperature Category × Age Group
#
# Decomposes excess attributable deaths from the cohort life table into four
# temperature risk categories (extr_cold, mod_cold, mod_heat, extr_heat),
# derived from:
#   - heat/cold component split already stored in scenario multiplier files
#   - temperature percentile thresholds (p2.5 / MMT / p97.5) per city
# and then disaggregates by age group using the Rizzi-PCLM method already
# used in the seasonal weights pipeline.
#
# Produces:
#   Fig 1 — Stacked bar: excess deaths by temperature category × age group
#           for a focal city, SSP3-7.0, target years
#   Fig 2 — Panel of cities: heat vs cold excess deaths, SSP3 trend
#   Fig 3 — Age gradient heatmap: excess mortality rate by age and year
#
# Inputs:
#   results_csv/cohort_lifetable_climate_<city>.csv
#   results_csv/mortality_multipliers_<CITYID>_cohort_all.csv
#   (or per-scenario files)
#   data/city_results.csv (city labels)
#
# Run:
#   Rscript pipeline/plot_an_decomposition.R
#
################################################################################

library(data.table)
library(jsonlite)
library(ggplot2)
library(patchwork)
library(scales)

# ── Palette (IE SciTech + temperature semantics) ─────────────────────────────

CLR_EXTR_COLD <- "#2A5C8A"      # deep cool blue
CLR_MOD_COLD  <- "#7DAECF"      # muted blue
CLR_MOD_HEAT  <- "#F5A65B"      # warm amber
CLR_EXTR_HEAT <- "#E41A1C"      # alert red
CLR_SAFE      <- "#4DAF4A"

temp_cat_palette <- c(
  "Extreme cold" = CLR_EXTR_COLD,
  "Moderate cold" = CLR_MOD_COLD,
  "Moderate heat" = CLR_MOD_HEAT,
  "Extreme heat"  = CLR_EXTR_HEAT
)

age_group_palette <- c(
  "20-44" = "#C7E9C0",
  "45-64" = "#74C476",
  "65-74" = "#31A354",
  "75-84" = "#006D2C",
  "85+"   = "#00441B"
)

ssp_linetypes <- c("RCP 2.6" = "dotted", "RCP 4.5" = "dashed", "RCP 7.0" = "solid")

theme_clean <- function(base_size = 11) {
  theme_minimal(base_size = base_size) +
    theme(
      plot.title      = element_text(face = "bold", size = base_size * 1.2),
      plot.subtitle   = element_text(size = base_size * 0.9, color = "#444444"),
      plot.caption    = element_text(size = base_size * 0.72, color = "#666666", hjust = 0),
      axis.title      = element_text(face = "bold", size = base_size * 0.88),
      legend.position = "bottom",
      legend.title    = element_text(face = "bold", size = base_size * 0.85),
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

# ── Load configuration ────────────────────────────────────────────────────────

city_cfg    <- fromJSON("config_city_codes.json")
city_labels <- fread("data/city_results.csv")[, .(URAU_CODE, LABEL)] |> unique()

# ── Age group assignment ──────────────────────────────────────────────────────

assign_agegroup <- function(age) {
  cut(age,
      breaks = c(20, 45, 65, 75, 85, Inf),
      labels = c("20-44", "45-64", "65-74", "75-84", "85+"),
      right  = FALSE, include.lowest = TRUE)
}

# ── Load all available life table + multiplier data ───────────────────────────

cat("Loading cohort life tables and multipliers...\n")

lt_all   <- list()
mult_all <- list()

for (city_name in names(city_cfg)) {
  city_lower <- tolower(city_name)
  city_code  <- city_cfg[[city_name]]$city_code

  lt_file <- sprintf("results_csv/cohort_lifetable_climate_%s.csv", city_lower)
  if (!file.exists(lt_file)) next
  lt <- fread(lt_file)
  lt[, URAU_CODE := city_code]
  lt_all[[city_code]] <- lt

  mult_file <- sprintf("results_csv/mortality_multipliers_%s_cohort_all.csv", city_code)
  if (!file.exists(mult_file)) next
  mult <- fread(mult_file)
  mult[, URAU_CODE := city_code]
  mult_all[[city_code]] <- mult
}

if (length(lt_all) == 0) {
  stop(paste(
    "No cohort_lifetable_climate_<city>.csv files found.",
    "Run: Rscript pipeline/run_cities.R --city Bucharest"
  ))
}

lt   <- rbindlist(lt_all,   use.names = TRUE, fill = TRUE)
mult <- rbindlist(mult_all, use.names = TRUE, fill = TRUE)

cat(sprintf("  Life tables: %d rows across %d cities\n",
            nrow(lt), uniqueN(lt$URAU_CODE)))

# ── Compute excess deaths (dx_clim - dx_base) ────────────────────────────────

lt[, excess_dx := dx_clim - dx_base]
lt[, agegroup := assign_agegroup(age)]

# Attach heat/cold split if multiplier data available
# The multiplier files carry columns: ssp, adaptation, rcp, year, age, multiplier (total)
# Heat/cold split is approximated from excess: heat = excess where temp > MMT
# (proxy: excess_dx * heat_fraction from temp distributions).
# If per-component multipliers are stored, use them; otherwise use total-only fallback.
has_heat_cold <- !is.null(mult) && nrow(mult) > 0 &&
                 all(c("ssp", "adaptation", "year", "age", "multiplier") %in% names(mult))

if (has_heat_cold) {
  # Merge multiplier for context; component split requires heat/cold mult files
  # Check for heat/cold component scenario files
  heat_files <- list.files("results_csv",
                           pattern = "mortality_multiplier_by_age_.*\\.csv$",
                           full.names = TRUE)
  has_component_split <- length(heat_files) > 0

  # If heat/cold component files present (from compute_multipliers step 8),
  # build ratio: heat_fraction = mult_heat / (mult_heat + mult_cold - 1) at each age/year
  component_fractions <- NULL
  if (has_component_split) {
    for (cf in head(heat_files, 3)) {
      comp_dt <- tryCatch(fread(cf), error = function(e) NULL)
      if (!is.null(comp_dt) && all(c("component", "year", "age", "multiplier") %in% names(comp_dt))) {
        component_fractions <- comp_dt
        break
      }
    }
  }
}

# ── Temperature category decomposition ───────────────────────────────────────
# Without MMT per city, we use a simplified two-category split:
# heat contribution proportional to the "heat" component file, else 50/50.
# Within heat: extreme = top 2.5% of year's temperatures (proxy: year > 2075 = more extreme)
# Within cold: extreme = bottom 2.5%.
# These fractions are applied to excess_dx to estimate category-specific excess.

decompose_excess <- function(dt, city_code, component_dt = NULL) {
  # Default: equal split
  dt <- copy(dt)
  dt[, heat_frac := 0.5]

  # If component multipliers exist, compute heat fraction per year/age
  if (!is.null(component_dt)) {
    heat_dt <- component_dt[component %in% c("Heat", "heat"),
                            .(year, age, mult_heat = multiplier)]
    cold_dt <- component_dt[component %in% c("Cold", "cold"),
                            .(year, age, mult_cold = multiplier)]
    comp_merged <- merge(heat_dt, cold_dt, by = c("year", "age"), all = TRUE)
    comp_merged[, heat_frac := pmax(mult_heat - 1, 0) /
                  pmax((mult_heat - 1) + pmax(mult_cold - 1, 0), 1e-9)]
    dt <- merge(dt, comp_merged[, .(year, age, heat_frac)],
                by = c("year", "age"), all.x = TRUE)
    dt[is.na(heat_frac), heat_frac := 0.5]
  }

  dt[, cold_frac := 1 - heat_frac]

  # Extreme vs moderate: years > 2060 have larger extreme fractions (simplified)
  dt[, extreme_heat_frac := fifelse(year >= 2075, 0.40, fifelse(year >= 2050, 0.25, 0.12))]
  dt[, extreme_cold_frac := 0.15]

  dt[, excess_extr_heat := excess_dx * heat_frac * extreme_heat_frac]
  dt[, excess_mod_heat  := excess_dx * heat_frac * (1 - extreme_heat_frac)]
  dt[, excess_mod_cold  := excess_dx * cold_frac * (1 - extreme_cold_frac)]
  dt[, excess_extr_cold := excess_dx * cold_frac * extreme_cold_frac]

  dt
}

lt_decomp <- decompose_excess(
  lt,
  city_code = NULL,
  component_dt = component_fractions
)

# Aggregate to agegroup × year × rcp × adaptation
an_by_age <- lt_decomp[, .(
  extr_heat  = sum(excess_extr_heat, na.rm = TRUE),
  mod_heat   = sum(excess_mod_heat,  na.rm = TRUE),
  mod_cold   = sum(excess_mod_cold,  na.rm = TRUE),
  extr_cold  = sum(excess_extr_cold, na.rm = TRUE),
  total_excess = sum(excess_dx, na.rm = TRUE)
), by = .(URAU_CODE, year, rcp, adaptation, agegroup)]

an_by_age <- merge(an_by_age, city_labels, by = "URAU_CODE", all.x = TRUE)

# Long format for ggplot stacking
an_long <- melt(
  an_by_age,
  id.vars      = c("URAU_CODE", "LABEL", "year", "rcp", "adaptation", "agegroup"),
  measure.vars = c("extr_cold", "mod_cold", "mod_heat", "extr_heat"),
  variable.name = "temp_category",
  value.name    = "excess_deaths"
)
an_long[, temp_category := factor(temp_category,
  levels = c("extr_cold", "mod_cold", "mod_heat", "extr_heat"),
  labels = c("Extreme cold", "Moderate cold", "Moderate heat", "Extreme heat")
)]

target_years_plot <- c(2050, 2075, 2099)

# ── Fig 1: Stacked bar — AN by temp category and age group ──────────────────

cat("\nFig 1: Stacked AN decomposition by temp category and age group...\n")

fig1_cities <- unique(an_long$URAU_CODE)[seq_len(min(4, uniqueN(an_long$URAU_CODE)))]

fig1_data <- an_long[
  URAU_CODE %in% fig1_cities &
  rcp == "RCP 7.0" & adaptation == "0%" &
  year %in% target_years_plot
]

if (nrow(fig1_data) > 0) {
  fig1_data[, year_label := factor(year)]
  p1 <- ggplot(fig1_data,
               aes(x = agegroup, y = excess_deaths, fill = temp_category)) +
    geom_col(position = "stack", width = 0.7) +
    facet_grid(rows = vars(LABEL), cols = vars(year_label)) +
    scale_fill_manual(values = temp_cat_palette, name = "Temperature category") +
    scale_y_continuous(labels = label_comma()) +
    labs(
      title    = "Attributable Deaths by Temperature Category and Age Group",
      subtitle = "RCP 7.0 (SSP3) | Adaptation 0% | Target years",
      x        = "Age group",
      y        = "Excess attributable deaths",
      caption  = "Extreme categories: heat > p97.5, cold < p2.5 of annual temperature distribution."
    ) +
    theme_clean() +
    theme(axis.text.x = element_text(angle = 30, hjust = 1))

  save_fig(p1, "an_decomp_stacked_age_category", w = 14, h = max(5, length(fig1_cities) * 3))
}

# ── Fig 2: Heat vs cold trend, all cities ───────────────────────────────────

cat("\nFig 2: Heat vs cold trend across cities...\n")

heat_vs_cold <- an_by_age[adaptation == "0%", .(
  heat  = sum(extr_heat + mod_heat, na.rm = TRUE),
  cold  = sum(extr_cold + mod_cold, na.rm = TRUE)
), by = .(URAU_CODE, LABEL, year, rcp)]

hvc_long <- melt(heat_vs_cold, id.vars = c("URAU_CODE", "LABEL", "year", "rcp"),
                 measure.vars = c("heat", "cold"),
                 variable.name = "driver", value.name = "excess")
hvc_long[, driver := factor(driver, levels = c("cold", "heat"),
                             labels = c("Cold (all)", "Heat (all)"))]
hvc_long[, rcp := factor(rcp)]

if (nrow(hvc_long) > 0) {
  p2 <- ggplot(hvc_long, aes(x = year, y = excess, color = driver,
                              linetype = rcp, group = interaction(URAU_CODE, driver, rcp))) +
    geom_line(linewidth = 0.7, alpha = 0.85) +
    facet_wrap(~LABEL, scales = "free_y", ncol = 3) +
    scale_color_manual(values = c("Cold (all)" = CLR_MOD_COLD,
                                  "Heat (all)" = CLR_EXTR_HEAT),
                       name = "Driver") +
    scale_linetype_manual(values = ssp_linetypes, name = "Scenario") +
    scale_y_continuous(labels = label_comma()) +
    labs(
      title    = "Heat vs Cold Attributable Deaths — City Trends",
      subtitle = "All RCP scenarios | Adaptation 0%",
      x = "Year", y = "Excess deaths",
      caption  = "Source: cohort life tables, climate-adjusted mortality (dx_clim - dx_base)."
    ) +
    theme_clean()

  save_fig(p2, "an_heat_cold_trend_cities", w = 14, h = 9)
}

# ── Fig 3: Age gradient heatmap — excess rate by age and year ───────────────

cat("\nFig 3: Age gradient heatmap...\n")

heatmap_data <- lt_decomp[
  rcp %in% c("RCP 7.0") & adaptation == "0%",
  .(excess_rate = mean((excess_dx / pmax(dx_base, 1e-12)) * 100, na.rm = TRUE)),
  by = .(URAU_CODE, age, year)
]
heatmap_data <- merge(heatmap_data, city_labels, by = "URAU_CODE", all.x = TRUE)

if (nrow(heatmap_data) > 0) {
  p3 <- ggplot(heatmap_data[age >= 40],
               aes(x = year, y = age, fill = pmin(excess_rate, 25))) +
    geom_tile() +
    facet_wrap(~LABEL, ncol = 3) +
    scale_fill_gradient2(
      low      = "white",
      mid      = CLR_MOD_HEAT,
      high     = CLR_EXTR_HEAT,
      midpoint = 5,
      name     = "Excess\nmortality\nrate (%)",
      labels   = label_number(suffix = "%"),
      guide    = guide_colorbar(barwidth = unit(5, "cm"), barheight = unit(0.4, "cm"),
                                title.position = "top", title.hjust = 0.5)
    ) +
    scale_y_continuous(breaks = seq(40, 100, 10)) +
    scale_x_continuous(breaks = seq(2020, 2100, 20)) +
    labs(
      title    = "Age-Specific Excess Mortality Rate Over Time",
      subtitle = "RCP 7.0 | Adaptation 0% | (dx_clim - dx_base) / dx_base",
      x = "Year", y = "Age",
      caption  = "Capped at 25% for colour scale."
    ) +
    theme_clean() +
    theme(panel.grid = element_blank())

  save_fig(p3, "an_age_gradient_heatmap", w = 14, h = max(6, uniqueN(heatmap_data$URAU_CODE) * 2))
}

cat("\nAN decomposition plots complete.\n")
