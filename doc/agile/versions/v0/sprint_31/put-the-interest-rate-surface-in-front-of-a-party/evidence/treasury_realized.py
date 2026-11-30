"""Measure the realized normal volatility of each US Treasury par yield term, and fit a one-factor
Gaussian (kappa, sigma) to its term structure, over several windows ending on the last date.

Usage: python3 -I treasury_realized.py <dir with par_<year>.csv files>
The files are the Treasury's daily par yield curve CSV, one per year, yields in percent.
"""
import csv
import datetime as dt
import glob
import math
import os
import sys

TERMS = {"1 Mo": 1 / 12, "3 Mo": 0.25, "6 Mo": 0.5, "1 Yr": 1, "2 Yr": 2, "3 Yr": 3, "5 Yr": 5,
         "7 Yr": 7, "10 Yr": 10, "20 Yr": 20, "30 Yr": 30}


def load(directory):
    rows = {}
    for path in glob.glob(os.path.join(directory, "par_*.csv")):
        with open(path, newline="") as fh:
            for r in csv.DictReader(fh):
                day = dt.datetime.strptime(r["Date"], "%m/%d/%Y").date()
                rows[day] = {t: float(r[t]) / 100 for t in TERMS if r.get(t) not in (None, "")}
    return [rows[d] | {"day": d} for d in sorted(rows)]


def realized(series, term, start):
    diffs = []
    for a, b in zip(series, series[1:]):
        if b["day"] >= start and term in a and term in b:
            diffs.append(b[term] - a[term])
    if len(diffs) < 50:
        return None, len(diffs)
    mean = sum(diffs) / len(diffs)
    sd = math.sqrt(sum((x - mean) ** 2 for x in diffs) / (len(diffs) - 1))
    m4 = sum((x - mean) ** 4 for x in diffs) / len(diffs)
    return (sd * math.sqrt(252), m4 / sd ** 4 - 3), len(diffs)


KAPPA_STEPS = 2000


def loading(k, m):
    return 1.0 if k == 0 else (1 - math.exp(-k * m)) / (k * m)


def fit(points):
    best = None
    for ki in range(0, KAPPA_STEPS):
        k = ki / KAPPA_STEPS
        g = {m: loading(k, m) for m in points}
        s = sum(g[m] * v for m, v in points.items()) / sum(x * x for x in g.values())
        err = math.sqrt(sum((g[m] * s - v) ** 2 for m, v in points.items()) / len(points))
        if best is None or err < best[2]:
            best = (k, s, err)
    return best


def main(directory):
    series = load(directory)
    last = series[-1]["day"]
    print(f"{len(series)} business days, {series[0]['day']} to {last}")
    windows = {"1y": 1, "5y": 5, "10y": 10, "20y": 20, "36y": 36}
    header = "term    " + "  ".join(f"{w:>14}" for w in windows)
    print("realized normal vol bp/yr (excess kurtosis of daily changes)")
    print(header)
    fits = {w: {} for w in windows}
    for term, m in TERMS.items():
        cells = []
        for w, years in windows.items():
            start = last - dt.timedelta(days=int(365.25 * years))
            got, _ = realized(series, term, start)
            if got is None:
                cells.append(f"{'-':>14}")
                continue
            vol, kurt = got
            if m >= 1:
                fits[w][m] = vol
            cells.append(f"{vol * 1e4:7.1f} ({kurt:4.1f})")
        print(f"{term:<6}  " + "  ".join(cells))
    print("one-factor Gaussian fit of the 1Y..30Y realized term structure (sigma*B(k,m)/m)")
    for w, points in fits.items():
        k, s, err = fit(points)
        edge = "  (at the edge of the search range; the optimum may lie outside it)" \
            if k in (0, (KAPPA_STEPS - 1) / KAPPA_STEPS) else ""
        print(f"  {w:>3}: kappa={k:.4f} sigma={s * 1e4:.1f}bp rmse={err * 1e4:.1f}bp{edge}")


if __name__ == "__main__":
    main(sys.argv[1])
