# Run the whole pipeline for a single city.
# This is the main entry point for generating all tables and figures
# for the LaTeX report.

# Load configuration (city parameters, age groups, etc.)
source("config.R")

# Run each script in order
scripts <- c(
  #"data/extract_eurostat_projections.R",  # Extract city-specific projections from Eurostat Excel files
  #"scripts_single_city/01_lifetable_pclm.R",
  "scripts_single_city/02_plot_rr_curves.R",
  "scripts_single_city/03_plot_rr_poster.R",
  "scripts_single_city/04_plot_temp_dist_rr.R",
  "scripts_single_city/05_plot_temp_evolution.R",
  "scripts_single_city/06_compute_mortality_multiplier_by_age.R",
  "scripts_single_city/07_compute_cohort_lifetable_financial.R",
  "scripts_single_city/08_plot_multiplier_decompo.R"
)

for (script in scripts) {
  cat(sprintf("Running %s...\n", script))
  source(script)
}