#!/usr/bin/env python3
"""Download ERA5 2023 6-hourly 2m temperature NetCDFs for a city.

Writes files to `data/2023_temp/{prefix}_2023_MM.nc` by default.
"""

import argparse
import sys
from pathlib import Path

import cdsapi

# Dataset to retrieve (ERA5 single levels)
DATASET = "reanalysis-era5-single-levels"

# Days for each month (2023 is not a leap year)
DAYS_IN_MONTH = {
    "01": 31,
    "02": 28,
    "03": 31,
    "04": 30,
    "05": 31,
    "06": 30,
    "07": 31,
    "08": 31,
    "09": 30,
    "10": 31,
    "11": 30,
    "12": 31,
}

# City bounding boxes and filename prefixes. Coordinates are [north, west, south, east]
CITY_CONFIGS = {
    "bucharest": {"area": [44.55, 25.95, 44.35, 26.25], "prefix": "bucharest"},
    "helsinki": {"area": [60.35, 24.80, 60.15, 25.15], "prefix": "helsinki"},
    "rome": {"area": [42.05, 12.30, 41.75, 12.70], "prefix": "rome"},
}


def parse_args():
    p = argparse.ArgumentParser(
        description="Download ERA5 2023 monthly NetCDFs for a city"
    )
    p.add_argument("--city", default="rome", help="City key: bucharest, helsinki, rome")
    p.add_argument("--outdir", default="data/2023_temp", help="Output directory")
    p.add_argument(
        "--dry-run",
        action="store_true",
        help="Print request payloads but do not call CDS",
    )
    return p.parse_args()


def main():
    args = parse_args()
    city_name = args.city.lower()
    if city_name not in CITY_CONFIGS:
        print(
            f"Unknown city: {city_name}. Choose from: {', '.join(CITY_CONFIGS.keys())}"
        )
        sys.exit(2)

    area = CITY_CONFIGS[city_name]["area"]
    prefix = CITY_CONFIGS[city_name]["prefix"]
    output_dir = Path(args.outdir)
    output_dir.mkdir(parents=True, exist_ok=True)

    cdsapi_conf = Path.home() / ".cdsapirc"
    if not cdsapi_conf.exists():
        print(
            f"Missing CDS API config: {cdsapi_conf}\nCreate it with:\nurl: https://cds.climate.copernicus.eu/api\nkey: <YOUR_CDS_API_KEY>"
        )
        sys.exit(1)

    client = cdsapi.Client()

    times = ["00:00", "06:00", "12:00", "18:00"]
    dry_run = getattr(args, "dry_run", False)

    for month, num_days in DAYS_IN_MONTH.items():
        days = [f"{d:02d}" for d in range(1, num_days + 1)]

        request = {
            "variable": ["2m_temperature"],
            "product_type": "reanalysis",
            "year": "2023",
            "month": month,
            "day": days,
            "time": times,
            "area": area,
            "format": "netcdf",
        }

        output_file = output_dir / f"{prefix}_2023_{month}.nc"
        if dry_run:
            print(f"Request for {month}/2023 for {city_name} -> {output_file}:")
            print(request)
            print("  (dry-run: not contacting CDS)")
            continue

        print(f"Downloading {month}/2023 for {city_name} to {output_file}...")
        try:
            client.retrieve(DATASET, request).download(str(output_file))
            print(f"  Done: {output_file}")
        except Exception as e:
            print("Download failed:", e)
            print(
                "Ensure your ~/.cdsapirc is correct and your cdsapi package is up-to-date."
            )
            sys.exit(1)

    print("\nAll months downloaded!")


if __name__ == "__main__":
    main()
