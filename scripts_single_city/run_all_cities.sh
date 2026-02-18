#!/usr/bin/env bash
set -euo pipefail

ROOT="$(cd "$(dirname "$0")/.." && pwd)"
cd "$ROOT"

orig_cfg="config.R"
bak_cfg="config.R.bak"

if [ ! -f "$orig_cfg" ]; then
  echo "config.R not found in project root"
  exit 1
fi

# Backup original config once
if [ ! -f "$bak_cfg" ]; then
  cp "$orig_cfg" "$bak_cfg"
fi

# Define cities: code|name|nuts
cities=(
  "RO001C|Bucharest|RO321"
  "FI001C|Helsinki|FI182"
  "IT001C|Rome|IT003"
)

mkdir -p logs

for entry in "${cities[@]}"; do
  IFS='|' read -r code name nuts <<< "$entry"
  echo "\n=== Running pipeline for: $name ($code / $nuts) ==="

  # Build new config.R: set city identifiers, then append rest of original without previous assignments
  echo "# Auto-generated config header for $name" > "$orig_cfg"
  echo "city_code <- \"${code}\"" >> "$orig_cfg"
  echo "city_name <- \"${name}\"" >> "$orig_cfg"
  echo "nuts3_code <- \"${nuts}\"" >> "$orig_cfg"
  echo "" >> "$orig_cfg"
  # Append remaining settings from backup, excluding earlier city assignments
  grep -v -E '^[[:space:]]*city_code' "$bak_cfg" | \
    grep -v -E '^[[:space:]]*city_name' | \
    grep -v -E '^[[:space:]]*nuts3_code' >> "$orig_cfg"

  # Run the sequence of single-city scripts, log output
  logfile="logs/${name}_pipeline.log"
  echo "Running scripts for $name, logging to $logfile"

  {
    echo "--- $(date) Starting pipeline for $name ---"
    Rscript data/extract_eurostat_projections.R || true
    Rscript scripts_single_city/01_lifetable_pclm.R || true
    Rscript scripts_single_city/02_plot_rr_curves.R || true
    Rscript scripts_single_city/03_plot_rr_poster.R || true
    Rscript scripts_single_city/04_plot_temp_dist_rr.R || true
    Rscript scripts_single_city/05_plot_temp_evolution.R || true
    Rscript scripts_single_city/06_compute_mortality_multiplier_by_age.R || true
    Rscript scripts_single_city/07_compute_cohort_lifetable_financial.R || true
    echo "--- $(date) Finished pipeline for $name ---"
  } &> "$logfile"

  echo "Finished $name — log: $logfile"

done

# Restore original config
mv "$bak_cfg" "$orig_cfg"

echo "Restored original config.R"

echo "All done. Logs in logs/" 
