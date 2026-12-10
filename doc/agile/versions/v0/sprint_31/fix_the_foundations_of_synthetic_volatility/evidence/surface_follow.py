"""How each latent FX surface follows its spot's volatility state on a run.

Reads the SYNTHETIC SURFACE FOLLOW lines of the synthetic service's log. Each line carries the
spot's variance now, the volatility the spot's state forecasts to the surface's shortest expiry,
and the surface's ATM volatility at that expiry. Prints, per pair, the first and last of each and
the correlation of the ATM with the forecast over the run, then the stressed pair against the
median of the others.

Usage: python3 surface_follow.py <service log> <stressed pair, e.g. USDJPY>
"""
import re
import statistics
import sys

FOLLOW = re.compile(r"SYNTHETIC SURFACE FOLLOW: 'synthetic\.latent\.fx\.fx_vol_surface\.(\w+)'"
                    r" spot variance (\S+) forecast (\w+) (\S+) atm \w+ (\S+)")


def series(log_path):
    out = {}
    with open(log_path, errors="replace") as f:
        for line in f:
            m = FOLLOW.search(line)
            if m:
                pair, variance, expiry, forecast, atm = m.groups()
                out.setdefault(pair.upper(), []).append(
                    (float(variance), expiry, float(forecast), float(atm)))
    return out


def correlation(x, y):
    if len(x) < 3 or statistics.pstdev(x) == 0.0 or statistics.pstdev(y) == 0.0:
        return float("nan")
    return statistics.correlation(x, y)


def main(log_path, stressed):
    paths = series(log_path)
    if not paths:
        print("No follow lines.")
        return
    print(f"{'pair':8} {'n':>3} {'expiry':6} {'fcst first':>10} {'fcst last':>9} "
          f"{'atm first':>9} {'atm last':>8} {'corr':>6}")
    rows = {}
    for pair in sorted(paths):
        p = paths[pair]
        forecast = [r[2] for r in p]
        atm = [r[3] for r in p]
        rows[pair] = (forecast, atm)
        print(f"{pair:8} {len(p):3d} {p[0][1]:6} {forecast[0]:10.4f} {forecast[-1]:9.4f} "
              f"{atm[0]:9.4f} {atm[-1]:8.4f} {correlation(forecast, atm):6.2f}")
    others = [rows[p] for p in rows if p != stressed]
    print()
    if stressed in rows and others:
        f, a = rows[stressed]
        print(f"{stressed}: forecast {f[0]:.4f} to {f[-1]:.4f}, ATM {a[0]:.4f} to {a[-1]:.4f}")
        print(f"others, median: forecast {statistics.median(o[0][0] for o in others):.4f} to "
              f"{statistics.median(o[0][-1] for o in others):.4f}, ATM "
              f"{statistics.median(o[1][0] for o in others):.4f} to "
              f"{statistics.median(o[1][-1] for o in others):.4f}")
    gaps = [abs(a[-1] - f[-1]) for f, a in rows.values()]
    print(f"last ATM less forecast, mean absolute over {len(gaps)} pairs: "
          f"{statistics.mean(gaps):.4f}")


if __name__ == "__main__":
    main(sys.argv[1], sys.argv[2].upper())
