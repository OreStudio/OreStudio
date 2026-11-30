"""Tabulate the derived USD ATM normal vols against the closed form of the model the history was
simulated from, and against ORE's pseudo market USD file as a labelled reference.

Usage: python3 -I compare_surface.py <derived.csv> <ore market_sabr.csv> <kappa> <sigma>
"""
import csv
import math
import re
import sys

EXPIRIES = ["1M", "3M", "6M", "1Y", "2Y", "3Y", "5Y", "7Y", "10Y", "15Y", "20Y", "30Y"]
TERMS = ["1Y", "2Y", "5Y", "10Y", "30Y"]


def years(label):
    n, u = int(label[:-1]), label[-1]
    return n / 12 if u == "M" else float(n)


def closed(k, s, e, t):
    m, T = years(t), years(e)
    return s * (1 - math.exp(-k * m)) / (k * m) * math.sqrt((1 - math.exp(-2 * k * T)) / (2 * k * T))


def main(derived_path, ore_path, k, s):
    derived = {}
    with open(derived_path) as fh:
        for r in csv.DictReader(fh):
            m = re.search(r"expiry=([0-9]+[MY])&term=([0-9]+[MY])&dimension=ATM", r["oresmd_uri"])
            if m:
                derived[(m.group(1), m.group(2))] = float(r["value"])
    ore = {}
    with open(ore_path) as fh:
        for row in csv.reader(fh):
            m = re.match(r"SWAPTION/RATE_NVOL/USD/SOFR/([0-9]+[MY])/([0-9]+[MY])/ATM$", row[1]) if len(row) > 2 else None
            if m:
                ore[(m.group(1), m.group(2))] = float(row[2])
    print("ATM normal vol, bp a year: derived / closed form / ORE pseudo reference")
    print("expiry " + "".join(f"{t:>20}" for t in TERMS))
    errs = []
    for e in EXPIRIES:
        cells = []
        for t in TERMS:
            d = derived.get((e, t))
            c = closed(k, s, e, t)
            o = ore.get((e, t))
            if d is not None:
                errs.append((d - c) / c)
            cells.append(f"{(d or 0) * 1e4:6.1f}/{c * 1e4:5.1f}/{(o * 1e4 if o else float('nan')):5.1f}")
        print(f"{e:>6} " + "".join(f"{x:>20}" for x in cells))
    errs_abs = sorted(abs(x) for x in errs)
    print(f"cells {len(errs)}: median |derived/closed - 1| = {errs_abs[len(errs_abs) // 2]:.1%}, max = {errs_abs[-1]:.1%}")


if __name__ == "__main__":
    main(sys.argv[1], sys.argv[2], float(sys.argv[3]), float(sys.argv[4]))
