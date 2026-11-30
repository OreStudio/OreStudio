"""Measure the skewness and excess kurtosis of h-day FX log returns from the ECB reference rates,
against the independent-day scaling the FX derivation uses: skew_1 / sqrt(h), kurt_1 / h.

A pair's rate is composed from two ECB rates against the euro, as the platform composes it.
Moments of h-day returns are taken over non-overlapping blocks, so each is an independent
sample; overlapping blocks would understate the error and are not used.

Usage: python3 -I fx_horizon_shape.py <ecb_fx.csv>   (columns ccy, fixing_date, value: ccy per EUR)
"""
import csv
import math
import sys
from collections import defaultdict

PAIRS = ["EURUSD", "GBPUSD", "USDJPY", "AUDCHF", "AUDJPY", "USDMXN", "EURTRY"]
HORIZONS = [1, 5, 21, 63, 126, 252]


def load(path):
    per = defaultdict(dict)
    with open(path, newline="") as fh:
        for r in csv.DictReader(fh):
            per[r["ccy"]][r["fixing_date"]] = float(r["value"])
    per["EUR"] = {d: 1.0 for d in per["USD"]}
    return per


def pair_series(per, pair):
    base, quote = pair[:3], pair[3:]
    days = sorted(set(per[base]) & set(per[quote]))
    return [math.log(per[quote][d] / per[base][d]) for d in days]


def moments(xs):
    n = len(xs)
    m = sum(xs) / n
    v = sum((x - m) ** 2 for x in xs) / n
    s = sum((x - m) ** 3 for x in xs) / n / v ** 1.5
    k = sum((x - m) ** 4 for x in xs) / n / v ** 2 - 3
    return s, k, n


def main(path):
    per = load(path)
    print("excess kurtosis of h-day returns (non-overlapping blocks): measured | independent-day prediction")
    print(f"{'pair':7}" + "".join(f"{h:>18}" for h in HORIZONS))
    for pair in PAIRS:
        logs = pair_series(per, pair)
        s1, k1, n1 = moments([b - a for a, b in zip(logs, logs[1:])])
        row = f"{pair:7}"
        for h in HORIZONS:
            rets = [logs[i + h] - logs[i] for i in range(0, len(logs) - h, h)]
            if len(rets) < 8:
                row += f"{'n<8':>18}"
                continue
            _, k, n = moments(rets)
            row += f"{k:8.2f} | {k1 / h:6.3f} "
        print(row)
    print("\nskewness of h-day returns: measured | independent-day prediction")
    for pair in PAIRS:
        logs = pair_series(per, pair)
        s1, _, _ = moments([b - a for a, b in zip(logs, logs[1:])])
        row = f"{pair:7}"
        for h in HORIZONS:
            rets = [logs[i + h] - logs[i] for i in range(0, len(logs) - h, h)]
            if len(rets) < 8:
                row += f"{'n<8':>18}"
                continue
            s, _, n = moments(rets)
            row += f"{s:8.2f} | {s1 / math.sqrt(h):6.3f} "
        print(row)
    n_blocks = {h: (len(pair_series(per, 'EURUSD')) - 1) // h for h in HORIZONS}
    print("\nindependent blocks per horizon:", n_blocks,
          "; the standard error of excess kurtosis is about sqrt(24/n) for normal data")


if __name__ == "__main__":
    main(sys.argv[1])
