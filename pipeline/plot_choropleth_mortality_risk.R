################################################################################
#
# Geospatial Mortality Risk Choropleths
#
# Produces city-level bubble maps on country choropleth backgrounds showing:
#   Fig 1 — Excess deaths bubble map (city dots) × country multiplier fill
#   Fig 2 — Excess mortality rate per 100k, SSP3, three target years
#   Fig 3 — SSP scenario comparison grid (RCP 2.6 / 4.5 / 7.0), year 2075
#
# Inputs:
#   results_csv/geospatial_lifetable_adapter.csv
#   results_csv/mortality_multiplier_by_age_country.csv   (for country fill)
#   data/CNTR_RG_20M_2020_4326.geojson
#
# Output: plots/choropleth_*.{pdf,png}
#
# Run:
#   Rscript pipeline/plot_choropleth_mortality_risk.R
#
################################################################################

library(data.table)
library(ggplot2)
library(sf)
library(patchwork)
library(scales)

# ── Palette (IE SciTech) ─────────────────────────────────────────────────────

CLR_RISK_HIGH  <- "#E41A1C"
CLR_RISK_LOW   <- "#2A5C8A"
CLR_RISK_MID   <- "#F0F0F0"
CLR_SAFE       <- "#4DAF4A"
CLR_COUNTRY_NA <- "#CCCCCC"

ssp_palette <- c("RCP 2.6" = "#2A5C8A", "RCP 4.5" = "#F0A500", "RCP 7.0" = "#E41A1C")

theme_map <- function() {
  theme_void() +
    theme(
      text             = element_text(family = "sans"),
      plot.title       = element_text(face = "bold", size = 13, hjust = 0),
      plot.subtitle    = element_text(size = 10, hjust = 0, margin = margin(b = 6)),
      plot.caption     = element_text(size = 7.5, color = "#666666", hjust = 0),
      legend.position  = "bottom",
      legend.title     = element_text(face = "bold", size = 9),
      legend.text      = element_text(size = 8),
      plot.background  = element_rect(fill = "white", color = NA),
      plot.margin      = margin(8, 8, 8, 8)
    )
}

save_fig <- function(p, name, w = 11, h = 8) {
  pdf_path <- file.path("plots", paste0(name, ".pdf"))
  png_path <- file.path("plots", paste0(name, ".png"))
  ggsave(pdf_path, p, width = w, height = h, device = cairo_pdf)
  ggsave(png_path, p, width = w, height = h, dpi = 300, bg = "white")
  cat(sprintf("  Saved: %s (.pdf + .png)\n", name))
}

if (!dir.exists("plots")) dir.create("plots")

# ── Load data ────────────────────────────────────────────────────────────────

cat("Loading geospatial adapter data...\n")

adapter_file <- "results_csv/geospatial_lifetable_adapter.csv"
if (!file.exists(adapter_file)) {
  stop(paste(
    "Missing adapter file. Run: Rscript pipeline/adapt_lifetable_to_geospatial.R",
    "to generate results_csv/geospatial_lifetable_adapter.csv"
  ))
}

adapter <- fread(adapter_file)
if (!all(c("URAU_CODE", "lat", "lon", "rcp", "year", "excess_deaths",
           "multiplier_mean", "CNTR_CODE") %in% names(adapter))) {
  stop("Adapter file is missing expected columns. Re-run adapt_lifetable_to_geospatial.R")
}

cat(sprintf("  Adapter rows: %s across %d cities and %d RCPs\n",
            format(nrow(adapter), big.mark = ","),
            uniqueN(adapter$URAU_CODE),
            uniqueN(adapter$rcp)))

# Country multipliers for background fill
country_mult_file <- "results_csv/mortality_multiplier_by_age_country.csv"
country_fill <- if (file.exists(country_mult_file)) {
  dt <- fread(country_mult_file)
  dt[component == "total" & age == 65, .(country_code, ssp, year, multiplier)]
} else {
  NULL
}

# Country geometry
geo_file <- "data/CNTR_RG_20M_2020_4326.geojson"
if (!file.exists(geo_file)) {
  stop("Missing data/CNTR_RG_20M_2020_4326.geojson")
}
cntr_sf <- sf::st_read(geo_file, quiet = TRUE)
id_col <- intersect(c("CNTR_ID", "id", "ISO2_CODE"), names(cntr_sf))[1]
cntr_sf[["_code"]] <- as.character(cntr_sf[[id_col]])

# Europe bounding box (LAEA 3035)
europe_xlim <- c(2.4e6, 7.6e6)
europe_ylim <- c(1.1e6, 5.6e6)

# ── Helper: make single panel ────────────────────────────────────────────────

make_risk_panel <- function(target_year, target_rcp, target_adapt = "0%",
                            ssp_code = NULL,
                            title_extra = NULL) {

  # City-level metrics
  city_data <- adapter[year == target_year & rcp == target_rcp &
                         adaptation == target_adapt & !is.na(lat) & !is.na(lon)]
  if (nrow(city_data) == 0) {
    message(sprintf("  No city data for year=%d rcp=%s adapt=%s", target_year, target_rcp, target_adapt))
    return(NULL)
  }

  # Country background fill
  fill_values <- NULL
  if (!is.null(country_fill) && !is.null(ssp_code)) {
    fill_values <- country_fill[ssp == ssp_code & year == target_year]
    cntr_map <- merge(cntr_sf, fill_values,
                      by.x = "_code", by.y = "country_code", all.x = TRUE)
  } else {
    cntr_map <- cntr_sf
    cntr_map$multiplier <- NA_real_
  }

  # City points (convert to sf for CRS-aware plotting)
  city_sf <- sf::st_as_sf(city_data, coords = c("lon", "lat"), crs = 4326)

  # Excess deaths range for bubble sizing
  pos_excess <- city_data[excess_deaths > 0]
  has_excess <- nrow(pos_excess) > 0
  size_max <- if (has_excess) max(pos_excess$excess_deaths, na.rm = TRUE) else 1

  subtitle <- sprintf(
    "%s | Adaptation %s | 1990–2019 baseline | age 20–100 cohort",
    target_rcp, target_adapt
  )
  if (!is.null(title_extra)) subtitle <- paste0(title_extra, "\n", subtitle)

  p <- ggplot(cntr_map) +
    geom_sf(aes(fill = multiplier), color = "white", linewidth = 0.2) +
    scale_fill_gradient2(
      low      = CLR_RISK_LOW,
      mid      = CLR_RISK_MID,
      high     = CLR_RISK_HIGH,
      midpoint = 1,
      na.value = CLR_COUNTRY_NA,
      name     = "Country\nmultiplier\n(age 65)",
      labels   = label_number(accuracy = 0.01),
      guide    = guide_colorbar(
        barwidth  = unit(6, "cm"),
        barheight = unit(0.4, "cm"),
        title.position = "top",
        title.hjust    = 0.5
      )
    ) +
    ggnewscale::new_scale_fill()

  # Bubble layer (only if ggnewscale available, else use colour)
  if (has_excess) {
    p <- p +
      geom_sf(
        data = city_sf,
        aes(size = pmax(excess_deaths, 0), color = multiplier_mean),
        alpha = 0.85, stroke = 0.25, shape = 21, fill = NA
      ) +
      scale_size_area(
        max_size = 10,
        name     = "Excess deaths",
        labels   = label_comma(),
        guide    = guide_legend(
          title.position = "top",
          override.aes   = list(alpha = 1)
        )
      ) +
      scale_color_gradient2(
        low      = CLR_RISK_LOW,
        mid      = CLR_RISK_MID,
        high     = CLR_RISK_HIGH,
        midpoint = 1,
        na.value = "grey70",
        name     = "City\nmultiplier\n(mean)",
        guide    = guide_colorbar(
          barwidth  = unit(4, "cm"),
          barheight = unit(0.4, "cm"),
          title.position = "top",
          title.hjust    = 0.5
        )
      )
  }

  p +
    coord_sf(crs = sf::st_crs(3035),
             xlim = europe_xlim, ylim = europe_ylim, expand = FALSE) +
    labs(
      title   = sprintf("Projected Mortality Risk — %d", target_year),
      subtitle = subtitle,
      caption = paste0(
        "City bubbles: size = excess deaths (climate vs baseline); ",
        "color = mean mortality multiplier.\n",
        "Country fill: total mortality multiplier at age 65."
      )
    ) +
    theme_map()
}

# ── Fig 1: SSP3 three target years ──────────────────────────────────────────

cat("\nFig 1: SSP3 — 2050 / 2075 / 2099\n")

panels_ssp3 <- lapply(c(2050, 2075, 2099), function(yr) {
  make_risk_panel(target_year  = yr,
                  target_rcp   = "RCP 7.0",
                  ssp_code     = "3",
                  title_extra  = NULL)
})
panels_ssp3 <- Filter(Negate(is.null), panels_ssp3)

if (length(panels_ssp3) == 3) {
  fig1 <- wrap_plots(panels_ssp3, ncol = 3) +
    plot_annotation(
      title   = "Escalating Mortality Risk Under SSP3-7.0",
      caption = "Source: EUcityProj pipeline — modular integration branch"
    )
  save_fig(fig1, "choropleth_ssp3_triplot", w = 20, h = 8)
} else if (length(panels_ssp3) > 0) {
  save_fig(panels_ssp3[[1]], "choropleth_ssp3_available", w = 11, h = 8)
}

# ── Fig 2: SSP scenario comparison — year 2075 ──────────────────────────────

cat("\nFig 2: RCP comparison — 2075\n")

rcp_configs <- list(
  list(rcp = "RCP 2.6", ssp = "1"),
  list(rcp = "RCP 4.5", ssp = "2"),
  list(rcp = "RCP 7.0", ssp = "3")
)

panels_rcps <- lapply(rcp_configs, function(cfg) {
  make_risk_panel(target_year = 2075,
                  target_rcp  = cfg$rcp,
                  ssp_code    = cfg$ssp,
                  title_extra = cfg$rcp)
})
panels_rcps <- Filter(Negate(is.null), panels_rcps)

if (length(panels_rcps) > 0) {
  fig2 <- wrap_plots(panels_rcps, ncol = length(panels_rcps)) +
    plot_annotation(
      title    = "Mortality Risk by Emission Scenario — 2075",
      subtitle = "Adaptation 0% | Age 20–100 cohort | 1990–2019 baseline",
      caption  = "Source: EUcityProj pipeline — modular integration branch"
    )
  save_fig(fig2, "choropleth_rcp_comparison_2075", w = 18, h = 8)
}

cat("\nChoropleth plots complete.\n")
