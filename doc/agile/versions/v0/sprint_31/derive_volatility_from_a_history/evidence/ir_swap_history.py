#!/usr/bin/env python3
"""Generate a daily swap rate history to feed the derived interest rate source.

The store a fresh environment builds holds one day of swap rates, which is not a history: the
derivation needs a return a day per window, and a window is 252 returns a year. This writes the
ORE market data text the shell's `marketdata import` reads, one line a day and term, so the
environment holds a history long enough to state a surface.

The levels are plausible and not observed: a short rate that wanders with a slow mean reversion,
carried to each term by a slope of the same path, so the terms move together as a curve does. The
seed is fixed, so two runs write the same file and a measurement over it can be repeated.
"""

import argparse
import datetime
import random

TERMS = ["2Y", "5Y", "10Y", "30Y"]
FIRST = datetime.date(2016, 11, 28)
LAST = datetime.date(2026, 11, 27)
SEED = 20261128

# The level each term sits at when the walk starts, in percent, and how much it moves in a day.
START = {"2Y": 1.30, "5Y": 1.75, "10Y": 2.20, "30Y": 2.55}
DAILY_STEP = 0.012
REVERSION = 0.0008


def business_days(first, last):
    day = first
    while day <= last:
        if day.weekday() < 5:
            yield day
        day += datetime.timedelta(days=1)


# The seeded spot-starting USD SOFR swap quote series the demo's curve blueprints name. A
# verification seeds into it rather than creating a series of its own, so the history and the
# blueprint that reads it are one series.
SERIES_ID = "f7a1b2c3-8d4e-4f60-9a2b-3c4d5e6f7081"


def sql_rows(points):
    """The INSERT statements that put a history in the system tenant's series table."""
    print("begin;")
    batch = []
    for day, term, level in points:
        batch.append(
            f"('{day:%Y%m%d}', {level / 100.0:.8f}, 'term={term}')"
        )
        if len(batch) == 500:
            emit(batch)
            batch = []
    if batch:
        emit(batch)
    print("commit;")


def emit(batch):
    rows = ",\n        ".join(batch)
    print(
        "insert into ores_marketdata_market_observations_tbl\n"
        "    (id, tenant_id, party_id, series_id, observation_datetime, oresmd_uri, value,\n"
        "     source, feed_id, valid_from, valid_to)\n"
        "select gen_random_uuid(),\n"
        "       ores_utility_system_tenant_id_fn(),\n"
        "       ores_iam_account_parties_system_party_id_fn(ores_utility_system_tenant_id_fn()),\n"
        f"       '{SERIES_ID}'::uuid,\n"
        "       to_timestamp(d || ' 17:00:00', 'YYYYMMDD HH24:MI:SS'),\n"
        "       'oresmd://ir/USD?type=quote&instrument=ir_swap&quote=rate&fwd_start=0D&tenor=1D&' || coord,\n"
        "       v::text, 'ore.verification', ores_utility_nil_uuid_fn(),\n"
        "       now(), ores_utility_infinity_timestamp_fn()\n"
        "from (values\n        " + rows + "\n     ) as t(d, v, coord);"
    )


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--sql", action="store_true", help="emit the system tenant's seed instead")
    args = parser.parse_args()
    rng = random.Random(SEED)
    # One factor drives the curve, and each term reads it through its own beta, so a day's move
    # is a parallel shift with a twist rather than four independent walks.
    beta = {"2Y": 1.20, "5Y": 1.00, "10Y": 0.75, "30Y": 0.45}
    level = dict(START)
    target = dict(START)
    lines = []
    points = []
    for day in business_days(FIRST, LAST):
        shock = rng.gauss(0.0, DAILY_STEP)
        twist = rng.gauss(0.0, DAILY_STEP * 0.25)
        for term in TERMS:
            level[term] += (beta[term] * shock + twist) + REVERSION * (target[term] - level[term])
            level[term] = max(level[term], 0.05)
            lines.append(
                f"{day.strftime('%Y%m%d')} IR_SWAP/RATE/USD/0D/1D/{term} {level[term] / 100.0:.8f}"
            )
            points.append((day, term, level[term]))
    if args.sql:
        sql_rows(points)
    else:
        print("\n".join(lines))


if __name__ == "__main__":
    main()
