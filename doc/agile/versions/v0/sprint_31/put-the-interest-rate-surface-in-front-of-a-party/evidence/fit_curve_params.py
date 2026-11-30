"""Fit a one-factor Gaussian (Vasicek/Hull-White) kappa and sigma per currency to ORE swaption ATM
normal vols, at the date each currency quotes the most cells, the later date on a tie.

Usage: python3 -I fit_curve_params.py <ore examples dir>
Prints one line per currency: date, cells, kappa, sigma (bp/yr), rmse (bp), and the worst cell.
"""
import math
import os
import re
import sys
from collections import defaultdict

KEY = re.compile(r"SWAPTION/RATE_NVOL/([A-Z]{3})/(?:[A-Z][A-Z0-9-]*/)?(\d+[MY])/(\d+[MY])/ATM$")


def years(label):
    n, u = int(label[:-1]), label[-1]
    return n / 12 if u == "M" else float(n)


def nvol(k, s, t, m):
    b = (1 - math.exp(-k * m)) / k
    return s * b / m * math.sqrt((1 - math.exp(-2 * k * t)) / (2 * k * t))


def normal_date(text):
    digits = re.sub(r"[^0-9]", "", text)
    if len(digits) != 8:
        return None
    if 1900 <= int(digits[:4]) <= 2100:
        return digits
    return digits[4:] + digits[2:4] + digits[:2]


def scan(root):
    grids = defaultdict(dict)
    for dirpath, _, files in os.walk(root):
        for name in files:
            if not name.endswith((".csv", ".txt")):
                continue
            with open(os.path.join(dirpath, name), errors="ignore") as fh:
                for line in fh:
                    if "SWAPTION/RATE_NVOL" not in line:
                        continue
                    parts = [p for p in re.split(r"[,\s]+", line.strip()) if p]
                    if len(parts) < 3:
                        continue
                    m = KEY.match(parts[1])
                    if not m:
                        continue
                    try:
                        value = float(parts[2])
                    except ValueError:
                        continue
                    date = normal_date(parts[0])
                    if date is None or date > "20261130":
                        continue
                    grids[(m.group(1), date)][(m.group(2), m.group(3))] = value
    return grids


def fit(grid):
    best = None
    for ki in range(1, 1500):
        k = ki / 2000
        g = {c: nvol(k, 1.0, years(c[0]), years(c[1])) for c in grid}
        s = sum(g[c] * v for c, v in grid.items()) / sum(x * x for x in g.values())
        err = math.sqrt(sum((g[c] * s - v) ** 2 for c, v in grid.items()) / len(grid))
        if best is None or err < best[2]:
            best = (k, s, err)
    return best


def main(root):
    grids = scan(root)
    chosen = {}
    for (ccy, date), grid in grids.items():
        current = chosen.get(ccy)
        if current is None or (len(grid), date) > (len(current[1]), current[0]):
            chosen[ccy] = (date, grid)
    print("ccy  date      cells  kappa   sigma_bp  rmse_bp  worst")
    for ccy, (date, grid) in sorted(chosen.items()):
        k, s, err = fit(grid)
        worst = max(grid.items(), key=lambda kv: abs(nvol(k, s, years(kv[0][0]), years(kv[0][1])) - kv[1]))
        (e, t), v = worst
        model = nvol(k, s, years(e), years(t))
        print(f"{ccy}  {date}  {len(grid):5d}  {k:.4f}  {s * 1e4:8.1f}  {err * 1e4:7.1f}  "
              f"{e}x{t} mkt {v * 1e4:.1f} model {model * 1e4:.1f}")


if __name__ == "__main__":
    main(sys.argv[1])
