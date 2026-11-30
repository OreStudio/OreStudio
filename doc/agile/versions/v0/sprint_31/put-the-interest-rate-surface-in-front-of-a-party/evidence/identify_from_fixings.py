#!/usr/bin/env python3
"""Measure the durable public history the store holds, and what it can identify.

Reads the two CSV exports of the fixing store (tmp/ir_fixings.csv, tmp/fx_fixings.csv,
written by the \copy commands in the runbook beside this script) and reports, for each
item: its sample size, the annualised size of a daily move, the shape of the returns, the
persistence of the level (AR(1)) and, where a currency carries several index tenors, the
measured term structure of rate volatility.

The point of the exercise is to say what is *identified* by the data and what is not,
before any generator parameter is chosen.
"""

import csv
import datetime
import math
import statistics
from collections import defaultdict

TRADING_DAYS = 252


def read(path):
    out = defaultdict(list)
    with open(path, newline="") as handle:
        for row in csv.DictReader(handle):
            # A missing or blank value is not a point; a marker such as "n/a" is not a number.
            try:
                value = float(row["value"])
            except (TypeError, ValueError):
                continue
            out[row["item"]].append((row["fix_date"], value))
    for item in out:
        out[item].sort()
    return out


def ir_item_name(uri):
    """The currency and the index tenor an interest rate fixing URI states."""
    rest = uri.split("oresmd://ir/", 1)[-1]
    ccy = rest.split("?", 1)[0]
    query = rest.split("?", 1)[-1]
    fields = dict(part.split("=", 1) for part in query.split("&") if "=" in part)
    tenor = fields.get("tenor", "ON")
    name = fields.get("name", "?")
    return ccy, tenor, name


def fx_pair_name(uri):
    rest = uri.split("oresmd://fx/", 1)[-1]
    base = rest.split("?", 1)[0]
    query = rest.split("?", 1)[-1]
    fields = dict(part.split("=", 1) for part in query.split("&") if "=" in part)
    return base + "/" + fields.get("ccy", "?"), fields.get("source", "?")


def diffs(points, scale):
    return [(points[i][1] - points[i - 1][1]) * scale for i in range(1, len(points))]


def log_returns(points):
    out = []
    for i in range(1, len(points)):
        previous, current = points[i - 1][1], points[i][1]
        if previous > 0.0 and current > 0.0:
            out.append(math.log(current / previous))
    return out


def autocorr(series, lag):
    if len(series) <= lag + 2:
        return float("nan")
    mean = statistics.fmean(series)
    numerator = sum((series[i] - mean) * (series[i - lag] - mean) for i in range(lag, len(series)))
    denominator = sum((value - mean) ** 2 for value in series)
    return numerator / denominator if denominator else float("nan")


def ar1(series):
    """The first-order autoregression of a level, and the half-life it implies in years."""
    if len(series) < 30:
        return float("nan"), float("nan")
    y = series[1:]
    x = series[:-1]
    mean_x, mean_y = statistics.fmean(x), statistics.fmean(y)
    covariance = sum((x[i] - mean_x) * (y[i] - mean_y) for i in range(len(x)))
    variance = sum((value - mean_x) ** 2 for value in x)
    if variance == 0:
        return float("nan"), float("nan")
    a = covariance / variance
    if not 0.0 < a < 1.0:
        return a, float("nan")
    return a, -math.log(2.0) / math.log(a) / TRADING_DAYS


def excess_kurtosis(series):
    n = len(series)
    if n < 4:
        return float("nan")
    mean = statistics.fmean(series)
    second = sum((v - mean) ** 2 for v in series) / n
    if second == 0.0:
        return float("nan")
    fourth = sum((v - mean) ** 4 for v in series) / n
    return fourth / (second * second) - 3.0


def skewness(series):
    n = len(series)
    if n < 3:
        return float("nan")
    mean = statistics.fmean(series)
    sd = math.sqrt(sum((v - mean) ** 2 for v in series) / n)
    if sd == 0:
        return float("nan")
    return sum(((v - mean) / sd) ** 3 for v in series) / n


def main():
    ir = read("tmp/ir_fixings.csv")
    fx = read("tmp/fx_fixings.csv")

    print("=" * 100)
    print("1. INTEREST RATE FIXINGS: the size and the shape of a daily move")
    print("=" * 100)
    print(f"{'ccy':<5}{'tenor':<6}{'index':<10}{'n':>6}{'from':>12}{'to':>12}"
          f"{'sd bp/day':>11}{'vol bp/yr':>11}{'AR1':>8}{'half-life y':>12}{'skew':>7}{'ex-kurt':>9}")
    overnight = {}
    by_ccy_tenor = {}
    for item, points in sorted(ir.items()):
        ccy, tenor, name = ir_item_name(item)
        moves = diffs(points, 1e4)
        if len(moves) < 30:
            continue
        sd = statistics.stdev(moves)
        a, half_life = ar1([p[1] for p in points])
        by_ccy_tenor[(ccy, tenor)] = (len(moves), sd)
        if tenor == "ON":
            overnight[ccy] = (len(moves), sd, a, half_life)
        print(f"{ccy:<5}{tenor:<6}{name:<10}{len(moves):>6}{points[0][0]:>12}{points[-1][0]:>12}"
              f"{sd:>11.2f}{sd * math.sqrt(TRADING_DAYS):>11.0f}{a:>8.3f}"
              f"{half_life:>12.2f}{skewness(moves):>7.2f}{excess_kurtosis(moves):>9.2f}")

    print()
    print("=" * 100)
    print("2. THE MEASURED TERM STRUCTURE OF RATE VOLATILITY, where more than the overnight is held")
    print("=" * 100)
    tenors_of = defaultdict(dict)
    for (ccy, tenor), value in by_ccy_tenor.items():
        tenors_of[ccy][tenor] = value

    def tenor_key(label):
        if label == "ON":
            return 0.0
        units = {"D": 1.0 / 365, "W": 7.0 / 365, "M": 1.0 / 12, "Y": 1.0}[label[-1]]
        return float(label[:-1]) * units

    print(f"{'ccy':<5}" + "".join(f"{t:>10}" for t in ["ON", "1W", "1M", "3M", "6M", "12M"])
          + "   ratio 6M/ON   history")
    for ccy in sorted(tenors_of):
        row = tenors_of[ccy]
        if len(row) < 2:
            continue
        cells = []
        for label in ["ON", "1W", "1M", "3M", "6M", "12M"]:
            value = row.get(label)
            cells.append(f"{value[1]:>10.2f}" if value else f"{'-':>10}")
        ratio = "n/a"
        if "ON" in row and "6M" in row and row["ON"][1] > 0:
            ratio = f"{row['6M'][1] / row['ON'][1]:.2f}"
        shortest = min(row.values(), key=lambda v: v[0])[0]
        print(f"{ccy:<5}" + "".join(cells) + f"   {ratio:>10}   {shortest} returns")

    print()
    print("=" * 100)
    print("3. THE LONGEST PILLAR EACH HISTORY CAN SUPPORT (a pillar needs 252 returns a year)")
    print("=" * 100)
    print(f"{'ccy':<5}{'returns':>9}{'max expiry (y)':>17}")
    for ccy, (n, sd, a, half_life) in sorted(overnight.items(), key=lambda kv: -kv[1][0]):
        print(f"{ccy:<5}{n:>9}{n / TRADING_DAYS:>17.1f}")

    print()
    print("=" * 100)
    print("4. FX FIXINGS: the shape and the clustering of a daily return, by source")
    print("=" * 100)
    by_source = defaultdict(list)
    for item, points in sorted(fx.items()):
        pair, source = fx_pair_name(item)
        returns = log_returns(points)
        if len(returns) < 250:
            continue
        kurt = excess_kurtosis(returns)
        by_source[source].append(
            (pair, len(returns), statistics.stdev(returns) * math.sqrt(TRADING_DAYS) * 100.0,
             skewness(returns), kurt, autocorr([abs(r) for r in returns], 1)))

    print(f"{'source':<12}{'pairs':>7}{'median vol %/yr':>17}{'median ex-kurt':>16}"
          f"{'median acf|r|':>15}{'pairs with vol < 0.5%':>23}")
    for source in sorted(by_source):
        rows = by_source[source]
        vols = sorted(r[2] for r in rows)
        kurts = sorted(r[4] for r in rows if not math.isnan(r[4]))
        acfs = sorted(r[5] for r in rows if not math.isnan(r[5]))
        flat = sum(1 for v in vols if v < 0.5)
        print(f"{source:<12}{len(rows):>7}{statistics.median(vols):>17.2f}"
              f"{statistics.median(kurts):>16.2f}{statistics.median(acfs):>15.2f}{flat:>23}")

    print()
    print("Detail, the four pairs a surface is usually read on, and every flat series:")
    print(f"{'pair':<9}{'source':<12}{'n':>6}{'vol %/yr':>10}{'skew':>7}{'ex-kurt':>9}{'acf|r|':>8}")
    wanted = {("EUR/USD", "ECB"), ("EUR/GBP", "ECB"), ("EUR/JPY", "ECB"), ("EUR/CHF", "ECB"),
              ("USD/CAD", "BOC"), ("USD/JPY", "BOC")}
    for source in sorted(by_source):
        for row in by_source[source]:
            pair, n, vol, skew, kurt, acf = row
            if (pair, source) in wanted or vol < 0.5:
                print(f"{pair:<9}{source:<12}{n:>6}{vol:>10.2f}{skew:>7.2f}{kurt:>9.2f}{acf:>8.2f}")

    print()
    print("=" * 100)
    print("5. WHAT A SAMPLE OF THIS SIZE CAN IDENTIFY (asymptotic standard errors)")
    print("=" * 100)
    print("The standard error a sample of n returns gives a normal-law statistic, under the")
    print("null that the returns are independent and Gaussian: the ratio of a measured")
    print("statistic to its standard error is how many standard errors from that null it sits.")
    print()
    print(f"{'sample':<46}{'n':>6}{'se(skew)':>10}{'se(ex-kurt)':>13}{'se(vol) %':>11}")
    for label, n in (("a five-year window of daily returns", 1260),
                     ("the two-year term-index series", 520),
                     ("the decade of ECB and central bank fixings", 2556),
                     ("the decade of one overnight fixing", 2160)):
        print(f"{label:<46}{n:>6}{math.sqrt(6.0 / n):>10.3f}"
              f"{math.sqrt(24.0 / n):>13.3f}{100.0 * math.sqrt(1.0 / (2.0 * n)):>11.2f}")

    print()
    print("Measured, against those standard errors:")
    for item, points in sorted(ir.items()):
        ccy, tenor, name = ir_item_name(item)
        if tenor != "ON" or len(points) < 1000:
            continue
        moves = diffs(points, 1e4)
        n = len(moves)
        kurt, skew = excess_kurtosis(moves), skewness(moves)
        print(f"  {ccy} {name:<8} {n:>5} returns: skew {skew:>7.2f}"
              f" ({abs(skew) / math.sqrt(6.0 / n):>6.1f} se),"
              f" ex-kurt {kurt:>7.1f} ({kurt / math.sqrt(24.0 / n):>6.1f} se)")
    for item, points in sorted(fx.items()):
        pair, source = fx_pair_name(item)
        if source != "ECB" or pair not in ("EUR/USD", "EUR/GBP", "EUR/JPY", "EUR/CHF"):
            continue
        returns = log_returns(points)
        n = len(returns)
        kurt, skew = excess_kurtosis(returns), skewness(returns)
        print(f"  {pair} {source:<8} {n:>5} returns: skew {skew:>7.2f}"
              f" ({abs(skew) / math.sqrt(6.0 / n):>6.1f} se),"
              f" ex-kurt {kurt:>7.1f} ({kurt / math.sqrt(24.0 / n):>6.1f} se)")
    for label, sample in (("term index EUR 3M", (ir.get(
            "oresmd://ir/EUR?type=fixing&index=ibor&name=EURIBOR&tenor=3M", []))),
            ):
        moves = diffs(sample, 1e4)
        if len(moves) > 30:
            n = len(moves)
            kurt, skew = excess_kurtosis(moves), skewness(moves)
            print(f"  {label:<20} {n:>5} returns: skew {skew:>7.2f}"
                  f" ({abs(skew) / math.sqrt(6.0 / n):>6.1f} se),"
                  f" ex-kurt {kurt:>7.1f} ({kurt / math.sqrt(24.0 / n):>6.1f} se)")


if __name__ == "__main__":
    main()
