"""Write a CMS swap-rate fixing history for one currency, from one calibrated Vasicek path.

Every term reads the same short-rate path, so the terms move together and the term structure of
volatility is the model's: sigma * B(kappa, m) / m. The par rate is read through the affine zero
rate, which is the approximation the derivation's projection also makes.

Usage:
  python3 -I cms_history.py --ccy USD --kappa 0.0075 --sigma 0.00846 --theta 0.04 \
      --to 2026-11-27 --years 30 --seed 7 --csv out.csv
Writes item,fixing_date,value rows. The item is oresmd://ir/<CCY>?type=fixing&index=swap&tenor=<T>.
"""
import argparse
import csv
import datetime as dt
import math
import random

TERMS = ["1Y", "2Y", "3Y", "5Y", "7Y", "10Y", "15Y", "20Y", "30Y"]


def zero_rate(r, m, k, s, theta):
    b = (1 - math.exp(-k * m)) / k
    a = (theta - s * s / (2 * k * k)) * (b - m) - s * s * b * b / (4 * k)
    return (-a + b * r) / m


def business_days(to, years):
    start = to - dt.timedelta(days=int(years * 365.25))
    day = start
    while day <= to:
        if day.weekday() < 5:
            yield day
        day += dt.timedelta(days=1)


def main():
    p = argparse.ArgumentParser()
    p.add_argument("--ccy", required=True)
    p.add_argument("--kappa", type=float, required=True)
    p.add_argument("--sigma", type=float, required=True)
    p.add_argument("--theta", type=float, required=True)
    p.add_argument("--to", required=True)
    p.add_argument("--years", type=int, default=30)
    p.add_argument("--seed", type=int, default=7)
    p.add_argument("--csv", required=True)
    a = p.parse_args()
    rng = random.Random(a.seed)
    dt_year = 1 / 252
    r = a.theta
    rows = 0
    with open(a.csv, "w", newline="") as fh:
        w = csv.writer(fh)
        w.writerow(["item", "fixing_date", "value"])
        for day in business_days(dt.date.fromisoformat(a.to), a.years):
            r += a.kappa * (a.theta - r) * dt_year + a.sigma * math.sqrt(dt_year) * rng.gauss(0, 1)
            for t in TERMS:
                m = float(t[:-1])
                item = f"oresmd://ir/{a.ccy}?type=fixing&index=swap&tenor={t}"
                w.writerow([item, day.isoformat(), f"{zero_rate(r, m, a.kappa, a.sigma, a.theta):.6f}"])
                rows += 1
    print(f"wrote {rows} fixings over {len(TERMS)} terms to {a.csv}")


if __name__ == "__main__":
    main()
