"""Fit a displaced square-root (CIR) short rate to the term structure of a par yield curve's
realised normal volatility.

The process runs dx = kappa (theta_x - x) dt + sigma sqrt(x) dW on x = r + shift. A zero yield of
term tau moves with x by B(tau) / tau, where B is the CIR bond loading with
gamma = sqrt(kappa^2 + 2 sigma^2), so its instantaneous normal volatility a year is
sigma sqrt(x) B(tau) / tau. The fit reads, over a window of daily fixings:

- the shift, from the square-root law itself: over quarters of daily moves of the 5Y term, the
  log of each quarter's spread is fitted to a constant plus 0.5 log(level + shift). The 5Y term is
  the middle of the curve; the 2Y term, nearer the policy rate, is twice as level-dependent and
  the 30Y term hardly at all, which one factor cannot reproduce at once;
- kappa and sigma, from the realised normal volatility of each term from 2Y to 30Y, by least
  squares against sigma sqrt(mean x) B(tau) / tau. B(tau) / tau falls with the term for every
  kappa and sigma, so the 1Y term, whose volatility is below the 2Y's, is reported but not
  fitted. kappa is searched from a stated floor, since the process needs a positive mean
  reversion and the history alone cannot tell a small one from none.

The input is a CSV of the stored fixings, columns item, fixing_date and value, with the term in
the item's tenor field, as the platform's fixings store writes it.

Usage: python3 -I fit_curve_process.py <fixings.csv> [--kappa-floor 0.01] [--window-years 10]
Prints the fitted parameters, the fit's RMSE and the measurements they rest on.
"""
import argparse
import csv
import math
import re
import sys
from collections import defaultdict

TERMS = {"1Y": 1, "2Y": 2, "3Y": 3, "5Y": 5, "7Y": 7, "10Y": 10, "20Y": 20, "30Y": 30}
FITTED_FROM = 2
SHIFT_TERM = "5Y"
QUARTER = 63


def load(path):
    series = defaultdict(dict)
    skipped = 0
    with open(path, newline="") as fh:
        for row in csv.DictReader(fh):
            m = re.search(r"tenor=([0-9]+[MY])", row["item"])
            if m:
                series[m.group(1)][row["fixing_date"]] = float(row["value"])
            else:
                skipped += 1
    if skipped:
        print(f"skipped {skipped} rows whose item names no tenor", file=sys.stderr)
    return series


def window(series, years):
    # ISO dates compare as strings, and a 29 February start still orders correctly.
    last = max(max(days) for days in series.values())
    first = f"{int(last[:4]) - years}{last[4:]}"
    return {t: {d: v for d, v in days.items() if d > first} for t, days in series.items()}


def realised(days):
    dates = sorted(days)
    moves = [days[b] - days[a] for a, b in zip(dates, dates[1:])]
    mean = sum(moves) / len(moves)
    return math.sqrt(sum((m - mean) ** 2 for m in moves) / (len(moves) - 1) * 252)


def quarters(days):
    dates = sorted(days)
    out = []
    for i in range(0, len(dates) - QUARTER, QUARTER):
        block = [days[d] for d in dates[i:i + QUARTER + 1]]
        moves = [b - a for a, b in zip(block, block[1:])]
        mean = sum(moves) / len(moves)
        sd = math.sqrt(sum((m - mean) ** 2 for m in moves) / (len(moves) - 1))
        if sd > 0:
            out.append((sum(block) / len(block), sd))
    return out


def fit_shift(blocks):
    best = None
    lowest = min(level for level, _ in blocks)
    for step in range(0, 2001):
        shift = step * 0.0001
        if lowest + shift <= 0:
            continue
        residuals = [math.log(sd) - 0.5 * math.log(level + shift) for level, sd in blocks]
        mean = sum(residuals) / len(residuals)
        err = sum((r - mean) ** 2 for r in residuals)
        if best is None or err < best[1]:
            best = (shift, err)
    return best[0]


def loading(kappa, sigma, tau):
    gamma = math.sqrt(kappa * kappa + 2 * sigma * sigma)
    e = math.exp(-gamma * tau)
    return 2 * (1 - e) / ((gamma + kappa) * (1 - e) + 2 * gamma * e)


def fit(vols, level, kappa_floor):
    best = None
    for k_step in range(0, 400):
        kappa = kappa_floor + k_step * 0.0025
        for s_step in range(1, 800):
            sigma = s_step * 0.0001
            err = 0.0
            for tau, vol in vols.items():
                model = sigma * math.sqrt(level) * loading(kappa, sigma, tau) / tau
                err += (model - vol) ** 2
            if best is None or err < best[2]:
                best = (kappa, sigma, err)
    kappa, sigma, err = best
    return kappa, sigma, math.sqrt(err / len(vols))


def main(argv):
    parser = argparse.ArgumentParser()
    parser.add_argument("fixings")
    parser.add_argument("--kappa-floor", type=float, default=0.01)
    parser.add_argument("--window-years", type=int, default=10)
    args = parser.parse_args(argv)

    series = window(load(args.fixings), args.window_years)
    if SHIFT_TERM not in series or len(series[SHIFT_TERM]) <= 2 * QUARTER:
        sys.exit(f"the fixings hold too little of the {SHIFT_TERM} term to fit the shift")
    vols = {TERMS[t]: realised(series[t]) for t in TERMS if t in series and len(series[t]) > 250}
    fitted = {t: v for t, v in vols.items() if t >= FITTED_FROM}
    term = series[SHIFT_TERM]
    level = sum(term.values()) / len(term)
    shift = fit_shift(quarters(term))
    kappa, sigma, rmse = fit(fitted, level + shift, args.kappa_floor)
    dates = sorted(term)

    print(f"window: {dates[0]} to {dates[-1]}, {len(term)} days of the {SHIFT_TERM} term")
    print("realised normal vol, bp a year: " +
          ", ".join(f"{t}Y {v * 1e4:.1f}" for t, v in sorted(vols.items())))
    print(f"shift from the square-root law of the {SHIFT_TERM} term: {shift:.4f}, "
          f"at a mean level of {level * 100:.2f}%")
    print(f"shift={shift:.4f} kappa={kappa:.4f} sigma={sigma:.4f} "
          f"rmse={rmse * 1e4:.1f}bp over {FITTED_FROM}Y to 30Y (kappa floor {args.kappa_floor})")
    print("fitted normal vol, bp a year: " + ", ".join(
        f"{t}Y {sigma * math.sqrt(level + shift) * loading(kappa, sigma, t) / t * 1e4:.1f}"
        for t in sorted(vols)))


if __name__ == "__main__":
    main(sys.argv[1:])
