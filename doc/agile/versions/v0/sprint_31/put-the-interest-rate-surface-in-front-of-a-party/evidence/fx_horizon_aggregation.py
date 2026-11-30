"""Check the temporal aggregation of the return shape against measured h-day moments.

For returns that are uncorrelated, with squares that are, the h-day sum has
  excess kurtosis  k_h = k_1/h + 6 (k_1 + 2)/h^2 * sum_{d=1}^{h-1} (h - d) rho_d
  skewness         s_h = [s_1 + 3/h * sum_{d=1}^{h-1} (h - d) l_d] / sqrt(h)
where rho_d is the autocorrelation of squared returns at lag d and l_d = E[r_t r_{t+d}^2] / sigma^3
is the leverage at lag d. Both are fitted as a * phi^d over lags 1..60, so a long horizon reads
two numbers and not sixty noisy ones. The independent-day scaling is the case rho = l = 0.

Usage: python3 -I fx_horizon_aggregation.py <ecb_fx.csv>
"""
import math
import os
import sys

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
from fx_horizon_shape import HORIZONS, PAIRS, load, moments, pair_series  # noqa: E402

MAX_LAG = 60


def acf_fit(xs):
    n = len(xs)
    m = sum(xs) / n
    r = [x - m for x in xs]
    var = sum(v * v for v in r) / n
    sq = [v * v for v in r]
    msq = sum(sq) / n
    vsq = sum((v - msq) ** 2 for v in sq) / n
    rho = [sum((sq[t] - msq) * (sq[t + d] - msq) for t in range(n - d)) / (n * vsq) for d in range(1, MAX_LAG + 1)]
    lev = [sum(r[t] * sq[t + d] for t in range(n - d)) / (n * var ** 1.5) for d in range(1, MAX_LAG + 1)]
    return fit_exp(rho), fit_exp(lev)


def fit_exp(series):
    # A coarse grid of a thousand decays, enough for evidence code.
    best = None
    for pi in range(0, 1000):
        phi = pi / 1000
        g = [phi ** (d + 1) for d in range(len(series))]
        den = sum(x * x for x in g)
        a = sum(s * x for s, x in zip(series, g)) / den if den else 0.0
        err = sum((s - a * x) ** 2 for s, x in zip(series, g))
        if best is None or err < best[2]:
            best = (a, phi, err)
    return best[0], best[1]


def weighted(a, phi, h):
    return sum((h - d) * a * phi ** d for d in range(1, h))


def main(path):
    per = load(path)
    print("pair    (a, phi) of rho_d | of l_d")
    rows = []
    for pair in PAIRS:
        logs = pair_series(per, pair)
        daily = [b - a for a, b in zip(logs, logs[1:])]
        s1, k1, _ = moments(daily)
        (ra, rp), (la, lp) = acf_fit(daily)
        print(f"{pair:7} ({ra:.3f}, {rp:.3f}) | ({la:.3f}, {lp:.3f})")
        rows.append((pair, logs, s1, k1, ra, rp, la, lp))
    print("\nexcess kurtosis by horizon: measured | aggregated | independent days")
    print(f"{'pair':7}" + "".join(f"{h:>24}" for h in HORIZONS))
    for pair, logs, s1, k1, ra, rp, la, lp in rows:
        line = f"{pair:7}"
        for h in HORIZONS:
            rets = [logs[i + h] - logs[i] for i in range(0, len(logs) - h, h)]
            _, k, _ = moments(rets)
            agg = k1 / h + 6 * (k1 + 2) / h ** 2 * weighted(ra, rp, h)
            line += f"{k:8.2f} |{agg:6.2f} |{k1 / h:6.3f} "
        print(line)
    print("\nskewness by horizon: measured | aggregated | independent days")
    for pair, logs, s1, k1, ra, rp, la, lp in rows:
        line = f"{pair:7}"
        for h in HORIZONS:
            rets = [logs[i + h] - logs[i] for i in range(0, len(logs) - h, h)]
            s, _, _ = moments(rets)
            agg = (s1 + 3 / h * weighted(la, lp, h)) / math.sqrt(h)
            line += f"{s:8.2f} |{agg:6.2f} |{s1 / math.sqrt(h):6.3f} "
        print(line)


if __name__ == "__main__":
    main(sys.argv[1])
