#!/usr/bin/env python3
"""
csv_to_latex_tables.py

Read EPV CSV outputs and write two LaTeX tables matching the layout in
`target.tex`.

Usage: csv_to_latex_tables.py <table_dir>
"""

import sys
import csv
import os


def read_csv(path):
    with open(path, newline="") as f:
        reader = csv.DictReader(f)
        return list(reader)


def fmt_num(x):
    if x is None or x == "" or x.upper() == "NA":
        return "TBD"
    try:
        return f"{float(x):.3f}"
    except Exception:
        return "TBD"


def percent_label(s):
    # escape percent for LaTeX
    return s.replace("%", "\\%")


def write_discount_table(rows, outpath, age, year):
    # sort by i (like '0%','2%') ascending
    def i_val(r):
        return float(r["i"].replace("%", ""))

    rows_sorted = sorted(rows, key=i_val)

    # group by Quantity: ddot_a_ then A_
    ann = [r for r in rows_sorted if r["Quantity"].startswith("ddot_a_")]
    ins = [r for r in rows_sorted if r["Quantity"].startswith("A_")]

    lines = []
    lines.append("\\begin{table}[htb]")
    lines.append("\\centering")
    lines.append(
        "\\caption{Values of $\\ddot a_{%d,%d}$ (whole-life annuity-due EPV) and $A_{%d,%d}$ (whole-life insurance EPV), for a cohort aged %d at year %d, under alternative discount rates $i$ and climate scenarios.}"
        % (age, year, age, year, age, year)
    )
    lines.append("\\vspace{2mm}")
    lines.append("\\begin{tabular}{llrrrrr}")
    lines.append("\\toprule")
    lines.append(
        " & $i$ & \\textbf{Base} & \\textbf{2.6} & \\textbf{4.5} & \\textbf{7.0} & \\textbf{8.5} \\\\"
    )
    lines.append("\\midrule")

    def write_group(group, label):
        first = True
        for r in group:
            left = label if first else ""
            first = False
            vals = [
                fmt_num(r.get("Base", "")),
                fmt_num(r.get("2.6", "")),
                fmt_num(r.get("4.5", "")),
                fmt_num(r.get("7.0", "")),
                fmt_num(r.get("8.5", "")),
            ]
            s = "{} & {} & {} & {} & {} & {} & {}".format(
                left, percent_label(r["i"]), vals[0], vals[1], vals[2], vals[3], vals[4]
            )
            # append LaTeX newline (\\)
            lines.append(s + " \\\\")

    write_group(ann, "$\\ddot a_{%d,%d}$" % (age, year))
    lines.append("\\midrule")
    write_group(ins, "$A_{%d,%d}$" % (age, year))

    lines.append("\\bottomrule")
    lines.append("\\end{tabular}")
    lines.append("\\end{table}")

    with open(outpath, "w") as f:
        f.write("\n".join(lines))


def write_age_year_table(rows, outpath):
    # sort by age then year
    def key(r):
        try:
            return (int(r.get("age", 0)), int(r.get("year", 0)))
        except Exception:
            return (0, 0)

    rows_sorted = sorted(rows, key=key)

    ann = [r for r in rows_sorted if r["Quantity"].startswith("ddot_a_")]
    ins = [r for r in rows_sorted if r["Quantity"].startswith("A_")]

    lines = []
    lines.append("\\begin{table}[htb]")
    lines.append("\\centering")
    # collect unique i shown in the file for caption (escape percent for LaTeX)
    iset = sorted({percent_label(r["i"]) for r in rows_sorted})
    lines.append(
        "\\caption{Values of $\\ddot a_{x,t}$ (whole-life annuity-due EPV) and $A_{x,t}$ (whole-life insurance EPV) by age $x$ and valuation time $t$, with $i=%s$.}"
        % (",".join(iset))
    )
    lines.append("\\vspace{2mm}")
    lines.append("\\begin{tabular}{lllrrrrr}")
    lines.append("\\toprule")
    lines.append(
        "\\textbf{Quantity} & $x$ & $t$ & \\textbf{Base} & \\textbf{2.6} & \\textbf{4.5} & \\textbf{7.0} & \\textbf{8.5} \\\\"
    )
    lines.append("\\midrule")

    def write_group(group, label):
        first = True
        for r in group:
            left = label if first else ""
            first = False
            vals = [
                fmt_num(r.get("Base", "")),
                fmt_num(r.get("2.6", "")),
                fmt_num(r.get("4.5", "")),
                fmt_num(r.get("7.0", "")),
                fmt_num(r.get("8.5", "")),
            ]
            s = "{} & {} & {} & {} & {} & {} & {} & {}".format(
                left,
                r.get("age", ""),
                r.get("year", ""),
                vals[0],
                vals[1],
                vals[2],
                vals[3],
                vals[4],
            )
            # append LaTeX newline (\\)
            lines.append(s + " \\\\")

    write_group(ann, "$\\ddot a_{x,t}$")
    lines.append("\\midrule")
    write_group(ins, "$A_{x,t}$")

    lines.append("\\bottomrule")
    lines.append("\\end{tabular}")
    lines.append("\\end{table}")

    with open(outpath, "w") as f:
        f.write("\n".join(lines))


def main():
    if len(sys.argv) < 2:
        table_dir = "tables"
    else:
        table_dir = sys.argv[1]

    # Prefer city-specific CSVs. Accept either '<city>_epv_age_year.csv' OR 'epv_age_year_<city>.csv'
    files = os.listdir(table_dir)

    cand_age_prefix = [f for f in files if f.endswith("_epv_age_year.csv")]
    cand_age_suffix = [
        f for f in files if f.startswith("epv_age_year_") and f.endswith(".csv")
    ]

    if len(cand_age_prefix) > 0:
        age_fname = cand_age_prefix[0]
        age_path = os.path.join(table_dir, age_fname)
        age_prefix = age_fname.replace("_epv_age_year.csv", "")
    elif len(cand_age_suffix) > 0:
        age_fname = cand_age_suffix[0]
        age_path = os.path.join(table_dir, age_fname)
        age_prefix = age_fname.replace("epv_age_year_", "").replace(".csv", "")
    else:
        age_path = os.path.join(table_dir, "epv_age_year.csv")
        age_prefix = None

    cand_disc_prefix = [f for f in files if f.endswith("_epv_discount_rate.csv")]
    cand_disc_suffix = [
        f for f in files if f.startswith("epv_discount_rate_") and f.endswith(".csv")
    ]
    if len(cand_disc_prefix) > 0:
        disc_fname = cand_disc_prefix[0]
        disc_path = os.path.join(table_dir, disc_fname)
        disc_prefix = disc_fname.replace("_epv_discount_rate.csv", "")
    elif len(cand_disc_suffix) > 0:
        disc_fname = cand_disc_suffix[0]
        disc_path = os.path.join(table_dir, disc_fname)
        disc_prefix = disc_fname.replace("epv_discount_rate_", "").replace(".csv", "")
    else:
        disc_path = os.path.join(table_dir, "epv_discount_rate.csv")
        disc_prefix = None

    if not os.path.exists(disc_path) or not os.path.exists(age_path):
        print("CSV inputs not found in", table_dir, file=sys.stderr)
        sys.exit(1)

    disc_rows = read_csv(disc_path)
    age_rows = read_csv(age_path)

    # extract age/year for discount table caption from the Quantity name in first row
    # Quantity like ddot_a_60_2025
    age = 60
    year = 2025
    for r in disc_rows:
        q = r.get("Quantity", "")
        if q.startswith("ddot_a_"):
            try:
                parts = q.split("_")
                age = int(parts[2])
                year = int(parts[3])
                break
            except Exception:
                pass

    # Write city-prefixed TeX files when possible, and keep generic filenames for compatibility
    if disc_prefix is not None:
        out_disc_city = os.path.join(table_dir, f"{disc_prefix}_epv_discount_rate.tex")
        write_discount_table(disc_rows, out_disc_city, age, year)
    # always write generic file as well
    out_disc_generic = os.path.join(table_dir, "epv_discount_rate.tex")
    write_discount_table(disc_rows, out_disc_generic, age, year)

    if age_prefix is not None:
        out_age_city = os.path.join(table_dir, f"{age_prefix}_epv_age_year.tex")
        write_age_year_table(age_rows, out_age_city)
    out_age_generic = os.path.join(table_dir, "epv_age_year.tex")
    write_age_year_table(age_rows, out_age_generic)

    print("Wrote LaTeX tables to", table_dir)


if __name__ == "__main__":
    main()
