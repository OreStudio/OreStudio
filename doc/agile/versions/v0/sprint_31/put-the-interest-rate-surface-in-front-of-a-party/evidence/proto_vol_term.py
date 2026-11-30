"""Compare the swaption normal vols the seeded short-rate curves imply against ORE's USD SOFR snapshot.

Gaussian one-factor (Vasicek/Hull-White) normal vol of a swap rate of tenor m, option expiry T,
read through the zero-rate approximation of the par rate:
  sigma_n(T, m) = sigma * B(m)/m * sqrt((1 - exp(-2 k T)) / (2 k T))
with B(m) = (1 - exp(-k m)) / k. CIR is read at its local Gaussian limit sigma * sqrt(r0).
"""
import csv
import math
import sys


def tenor_years(label):
    n, u = int(label[:-1]), label[-1]
    return n / 12 if u == "M" else float(n)


def gaussian_nvol(k, sigma, T, m):
    b = (1 - math.exp(-k * m)) / k if k > 1e-9 else m
    damp = math.sqrt((1 - math.exp(-2 * k * T)) / (2 * k * T)) if k > 1e-9 else 1.0
    return sigma * b / m * damp


def load(path):
    grid = {}
    with open(path) as fh:
        for row in csv.reader(fh):
            if len(row) < 3 or not row[1].startswith("SWAPTION/RATE_NVOL/USD/SOFR/") or not row[1].endswith("/ATM"):
                continue
            _, _, _, _, exp, term, _ = row[1].split("/")
            grid[(exp, term)] = float(row[2])
    return grid


def fit(grid):
    best = None
    for ki in range(1, 400):
        k = ki / 1000
        num = den = 0.0
        for (e, t), v in grid.items():
            g = gaussian_nvol(k, 1.0, tenor_years(e), tenor_years(t))
            num += g * v
            den += g * g
        s = num / den
        err = math.sqrt(sum((gaussian_nvol(k, s, tenor_years(e), tenor_years(t)) - v) ** 2 for (e, t), v in grid.items()) / len(grid))
        if best is None or err < best[2]:
            best = (k, s, err)
    return best


def main(path):
    grid = load(path)
    cells = [("1Y", "1Y"), ("1Y", "10Y"), ("5Y", "5Y"), ("10Y", "10Y"), ("10Y", "30Y"), ("20Y", "10Y")]
    seeded = {
        "VASICEK k=0.5 s=0.010": (0.5, 0.010),
        "CIR k=0.55 s=0.008 r0=0.04 (local)": (0.55, 0.008 * math.sqrt(0.04)),
        "adapter HW k=0.05 s=0.010": (0.05, 0.010),
    }
    print(f"ORE USD SOFR ATM normal vols, {len(grid)} cells, in bp a year")
    print("cell      market  " + "  ".join(f"{n[:26]:>26}" for n in seeded))
    for e, t in cells:
        if (e, t) not in grid:
            continue
        line = f"{e:>3}x{t:<4} {grid[(e, t)] * 1e4:7.1f}  "
        line += "  ".join(f"{gaussian_nvol(k, s, tenor_years(e), tenor_years(t)) * 1e4:26.1f}" for k, s in seeded.values())
        print(line)
    k, s, err = fit(grid)
    print(f"best one-factor Gaussian fit over the grid: k={k:.3f} sigma={s * 1e4:.1f}bp rmse={err * 1e4:.1f}bp")
    worst = max(grid.items(), key=lambda kv: abs(gaussian_nvol(k, s, tenor_years(kv[0][0]), tenor_years(kv[0][1])) - kv[1]))
    (e, t), v = worst
    print(f"worst cell of the fit: {e}x{t} market {v * 1e4:.1f} model {gaussian_nvol(k, s, tenor_years(e), tenor_years(t)) * 1e4:.1f}")


if __name__ == "__main__":
    main(sys.argv[1])
