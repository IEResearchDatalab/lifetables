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
    with open(path, newline='') as f:
        reader = csv.DictReader(f)
        return list(reader)

def fmt_num(x):
    if x is None or x == '' or x.upper() == 'NA':
        return 'TBD'
    try:
        return f"{float(x):.3f}"
    except Exception:
        return 'TBD'

def percent_label(s):
    # escape percent for LaTeX
    return s.replace('%', '\\%')

def write_discount_table(rows, outpath, age, year):
    # sort by i (like '0%','2%') ascending
    def i_val(r):
        return float(r['i'].replace('%',''))
    rows_sorted = sorted(rows, key=i_val)

    # group by Quantity: ddot_a_ then A_
    ann = [r for r in rows_sorted if r['Quantity'].startswith('ddot_a_')]
    ins = [r for r in rows_sorted if r['Quantity'].startswith('A_')]

    lines = []
    lines.append('\\begin{table}[htb]')
    lines.append('\\centering')
    lines.append('\\caption{Values of $\\ddot a_{%d,%d}$ (whole-life annuity-due EPV) and $A_{%d,%d}$ (whole-life insurance EPV), for a cohort aged %d at year %d, under alternative discount rates $i$ and climate scenarios.}' % (age, year, age, year, age, year))
    lines.append('\\vspace{2mm}')
    lines.append('\\begin{tabular}{llrrrrr}')
    lines.append('\\toprule')
    lines.append(' & $i$ & \\textbf{Base} & \\textbf{2.6} & \\textbf{4.5} & \\textbf{7.0} & \\textbf{8.5} \\\\')
    lines.append('\\midrule')

    def write_group(group, label):
        first = True
        for r in group:
            left = label if first else ''
            first = False
            vals = [fmt_num(r.get('Base','')),
                    fmt_num(r.get('2.6','')),
                    fmt_num(r.get('4.5','')),
                    fmt_num(r.get('7.0','')),
                    fmt_num(r.get('8.5',''))]
            s = "{} & {} & {} & {} & {} & {} & {}".format(
                left,
                percent_label(r['i']),
                vals[0], vals[1], vals[2], vals[3], vals[4]
            )
            # append LaTeX newline (\\)
            lines.append(s + " \\\\")

    write_group(ann, '$\\ddot a_{%d,%d}$' % (age, year))
    lines.append('\\midrule')
    write_group(ins, '$A_{%d,%d}$' % (age, year))

    lines.append('\\bottomrule')
    lines.append('\\end{tabular}')
    lines.append('\\end{table}')

    with open(outpath, 'w') as f:
        f.write('\n'.join(lines))

def write_age_year_table(rows, outpath):
    # sort by age then year
    def key(r):
        try:
            return (int(r.get('age',0)), int(r.get('year',0)))
        except Exception:
            return (0,0)
    rows_sorted = sorted(rows, key=key)

    ann = [r for r in rows_sorted if r['Quantity'].startswith('ddot_a_')]
    ins = [r for r in rows_sorted if r['Quantity'].startswith('A_')]

    lines = []
    lines.append('\\begin{table}[htb]')
    lines.append('\\centering')
    # collect unique i shown in the file for caption (escape percent for LaTeX)
    iset = sorted({percent_label(r['i']) for r in rows_sorted})
    lines.append('\\caption{Values of $\\ddot a_{x,t}$ (whole-life annuity-due EPV) and $A_{x,t}$ (whole-life insurance EPV) by age $x$ and valuation time $t$, with $i=%s$.}' % (','.join(iset)))
    lines.append('\\vspace{2mm}')
    lines.append('\\begin{tabular}{lllrrrrr}')
    lines.append('\\toprule')
    lines.append('\\textbf{Quantity} & $x$ & $t$ & \\textbf{Base} & \\textbf{2.6} & \\textbf{4.5} & \\textbf{7.0} & \\textbf{8.5} \\\\')
    lines.append('\\midrule')

    def write_group(group, label):
        first = True
        for r in group:
            left = label if first else ''
            first = False
            vals = [fmt_num(r.get('Base','')),
                    fmt_num(r.get('2.6','')),
                    fmt_num(r.get('4.5','')),
                    fmt_num(r.get('7.0','')),
                    fmt_num(r.get('8.5',''))]
            s = "{} & {} & {} & {} & {} & {} & {} & {}".format(
                left,
                r.get('age',''),
                r.get('year',''),
                vals[0], vals[1], vals[2], vals[3], vals[4]
            )
            # append LaTeX newline (\\)
            lines.append(s + " \\\\")

    write_group(ann, '$\\ddot a_{x,t}$')
    lines.append('\\midrule')
    write_group(ins, '$A_{x,t}$')

    lines.append('\\bottomrule')
    lines.append('\\end{tabular}')
    lines.append('\\end{table}')

    with open(outpath, 'w') as f:
        f.write('\n'.join(lines))

def main():
    if len(sys.argv) < 2:
        table_dir = 'tables'
    else:
        table_dir = sys.argv[1]

    disc_path = os.path.join(table_dir, 'epv_discount_rate.csv')
    age_path = os.path.join(table_dir, 'epv_age_year.csv')

    if not os.path.exists(disc_path) or not os.path.exists(age_path):
        print('CSV inputs not found in', table_dir, file=sys.stderr)
        sys.exit(1)

    disc_rows = read_csv(disc_path)
    age_rows = read_csv(age_path)

    # extract age/year for discount table caption from the Quantity name in first row
    # Quantity like ddot_a_60_2025
    age = 60
    year = 2025
    for r in disc_rows:
        q = r.get('Quantity','')
        if q.startswith('ddot_a_'):
            try:
                parts = q.split('_')
                age = int(parts[2]); year = int(parts[3]); break
            except Exception:
                pass

    write_discount_table(disc_rows, os.path.join(table_dir, 'epv_discount_rate.tex'), age, year)
    write_age_year_table(age_rows, os.path.join(table_dir, 'epv_age_year.tex'))
    print('Wrote LaTeX tables to', table_dir)

if __name__ == '__main__':
    main()
