"""Measure how the normal volatility of US Treasury par yields depends on the level of the yield, and
how often a one-factor process fitted to them goes below zero.

The elasticity beta in vol = c * level^beta separates the candidate short-rate processes. A normal
process (Vasicek, Hull-White) has beta 0, a square-root process (CIR) has beta 0.5, and a log-normal
process (Black-Karasinski) has beta 1. A displaced process vol = c * (level + shift)^beta is fitted
too, because a displacement lets a square-root process go below zero.

Usage: python3 -I level_dependence.py <dir with par_<year>.csv files>
"""
import csv
import datetime as dt
import glob
import math
import os
import random
import sys

TERMS = ["3 Mo", "1 Yr", "2 Yr", "5 Yr", "10 Yr", "30 Yr"]
WINDOW = 63


def load(directory):
    rows = {}
    for path in glob.glob(os.path.join(directory, "par_*.csv")):
        with open(path, newline="") as fh:
            for r in csv.DictReader(fh):
                day = dt.datetime.strptime(r["Date"], "%m/%d/%Y").date()
                rows[day] = {t: float(r[t]) / 100 for t in TERMS if r.get(t) not in (None, "", "N/A")}
    return [rows[d] | {"day": d} for d in sorted(rows)]


def windows(series, term):
    points = [(s["day"], s[term]) for s in series if term in s]
    out = []
    for i in range(0, len(points) - WINDOW, WINDOW):
        block = points[i:i + WINDOW + 1]
        diffs = [b[1] - a[1] for a, b in zip(block, block[1:])]
        mean = sum(diffs) / len(diffs)
        sd = math.sqrt(sum((x - mean) ** 2 for x in diffs) / (len(diffs) - 1)) * math.sqrt(252)
        level = sum(p[1] for p in block) / len(block)
        out.append((level, sd))
    return out


def ols(xs, ys):
    mx, my = sum(xs) / len(xs), sum(ys) / len(ys)
    sxx = sum((x - mx) ** 2 for x in xs)
    sxy = sum((x - mx) * (y - my) for x, y in zip(xs, ys))
    beta = sxy / sxx
    resid = [y - my - beta * (x - mx) for x, y in zip(xs, ys)]
    se = math.sqrt(sum(r * r for r in resid) / (len(xs) - 2) / sxx)
    syy = sum((y - my) ** 2 for y in ys)
    return beta, se, 1 - sum(r * r for r in resid) / syy


def elasticity(ws, shift):
    pts = [(math.log(l + shift), math.log(v)) for l, v in ws if l + shift > 1e-4 and v > 0]
    return ols([p[0] for p in pts], [p[1] for p in pts])


def by_bucket(ws):
    edges = [-1, 0.005, 0.01, 0.02, 0.03, 0.04, 0.05, 0.06, 0.08, 1]
    out = []
    for lo, hi in zip(edges, edges[1:]):
        vols = sorted(v for l, v in ws if lo <= l < hi)
        if vols:
            out.append((lo, hi, len(vols), vols[len(vols) // 2]))
    return out


def simulate(model, r0, kappa, theta, sigma, shift, years, paths, seed=7):
    rng = random.Random(seed)
    dt_ = 1 / 252
    steps = int(years * 252)
    below0 = below_m1 = below_m3 = 0
    minima = []
    for _ in range(paths):
        r = r0
        low = r
        for _ in range(steps):
            z = rng.gauss(0, 1)
            if model == "vasicek":
                r += kappa * (theta - r) * dt_ + sigma * math.sqrt(dt_) * z
            else:
                x = max(r + shift, 0.0)
                r += kappa * (theta - r) * dt_ + sigma * math.sqrt(x) * math.sqrt(dt_) * z
                r = max(r, -shift)
            low = min(low, r)
        below0 += low < 0
        below_m1 += low < -0.01
        below_m3 += low < -0.03
        minima.append(low)
    minima.sort()
    return below0 / paths, below_m1 / paths, below_m3 / paths, minima[len(minima) // 20]


def main(directory):
    series = load(directory)
    print(f"{len(series)} business days, {series[0]['day']} to {series[-1]['day']}")
    print(f"window {WINDOW} days; fit log(vol) = a + beta*log(level + shift)")
    print(f"{'term':6} {'n':>4} {'beta s=0':>14} {'R2':>5} {'beta s=1%':>14} {'R2':>5} {'beta s=2%':>14} {'R2':>5}")
    for term in TERMS:
        ws = windows(series, term)
        row = f"{term:6} {len(ws):4d}"
        for shift in (0.0, 0.01, 0.02):
            b, se, r2 = elasticity(ws, shift)
            row += f" {b:6.2f} +- {se:4.2f} {r2:5.2f}"
        print(row)
    print("\nmedian normal vol bp/yr by level bucket")
    for term in ("2 Yr", "10 Yr"):
        print(term)
        for lo, hi, n, med in by_bucket(windows(series, term)):
            print(f"  level {max(lo, 0) * 100:4.1f}%..{min(hi, 0.2) * 100:4.1f}%  n={n:3d}  vol={med * 1e4:6.1f}")
    low = min((s.get("3 Mo", 1), s["day"]) for s in series)
    print(f"\nlowest 3M yield {low[0] * 100:.2f}% on {low[1]}; days below zero at any term: "
          f"{sum(1 for s in series if any(v < 0 for k, v in s.items() if k != 'day'))}")

    print("\n30-year paths from r0=4%, theta=4%, 2000 paths: P(min<0), P(min<-1%), P(min<-3%), 5th pct min")
    cases = [
        ("vasicek", 0.002, 0.00847, 0.0, "10y Treasury fit, kappa 0.002"),
        ("vasicek", 0.05, 0.00847, 0.0, "kappa 0.05, as the adapter's constant"),
        ("vasicek", 0.15, 0.00847, 0.0, "kappa 0.15"),
        ("cir", 0.05, 0.00847 / math.sqrt(0.04), 0.0, "CIR, same vol at 4%"),
        ("cir", 0.05, 0.00847 / math.sqrt(0.05), 0.01, "displaced CIR, shift 1%"),
        ("cir", 0.05, 0.00847 / math.sqrt(0.06), 0.02, "displaced CIR, shift 2%"),
    ]
    for model, kappa, sigma, shift, label in cases:
        p0, p1, p3, q5 = simulate(model, 0.04, kappa, 0.04, sigma, shift, 30, 2000)
        print(f"  {label:40} {p0:5.2f} {p1:5.2f} {p3:5.2f} {q5 * 100:6.2f}%")


if __name__ == "__main__":
    main(sys.argv[1])
