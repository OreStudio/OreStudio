"""The gap between where each latent FX surface starts and the derived quotes of its pair.

Reads the SYNTHETIC SURFACE START lines of the synthetic service's log and the CSV that
derived_fx_atm_latest.sql writes, and prints, per pair, the start's ATM volatility, the
derived ATM volatility, and their gap at each expiry both carry, then a summary.

Usage: python3 surface_start_gap.py <service log> <derived ATM csv>
"""
import re
import statistics
import sys

START = re.compile(r"SYNTHETIC SURFACE START: 'synthetic\.latent\.fx\.fx_vol_surface\.(\w+)'"
                   r".*?rho=(\S+) eta=(\S+) atm (.*)$")
URI = re.compile(r"oresmd://fx/(\w+)\?.*ccy=(\w+)&expiry=(\w+)&strike_label=ATM")


def starts(log_path):
    out = {}
    with open(log_path, errors="replace") as f:
        for line in f:
            m = START.search(line)
            if not m:
                continue
            pair, rho, eta, atm = m.groups()
            out[pair.upper()] = {
                "rho": float(rho),
                "eta": float(eta),
                "atm": {k: float(v) for k, v in (p.split("=") for p in atm.split())},
            }
    return out


def derived(csv_path):
    out = {}
    with open(csv_path) as f:
        for line in f:
            uri, value = line.strip().rsplit(",", 1)
            m = URI.search(uri)
            if m:
                base, quote, expiry = m.groups()
                out.setdefault(base + quote, {})[expiry] = float(value)
    return out


def main(log_path, csv_path):
    law = starts(log_path)
    quotes = derived(csv_path)
    gaps = []
    print(f"{'pair':8} {'expiry':6} {'start':>7} {'derived':>8} {'gap':>7}")
    for pair in sorted(law):
        if pair not in quotes:
            continue
        for expiry, start in law[pair]["atm"].items():
            if expiry in quotes[pair]:
                gap = start - quotes[pair][expiry]
                gaps.append((pair, expiry, gap))
                print(f"{pair:8} {expiry:6} {start:7.4f} {quotes[pair][expiry]:8.4f} {gap:+7.4f}")
    if not gaps:
        print("No pair has both a start and derived quotes.")
        return
    values = [g for _, _, g in gaps]
    print()
    print(f"pairs: {len({p for p, _, _ in gaps})}, points: {len(values)}")
    print(f"gap mean {statistics.mean(values):+.4f}, median {statistics.median(values):+.4f}, "
          f"mean absolute {statistics.mean(abs(v) for v in values):.4f}")
    worst = max(gaps, key=lambda g: abs(g[2]))
    print(f"largest: {worst[0]} {worst[1]} {worst[2]:+.4f}")
    print("shape: rho " + ", ".join(sorted({f"{law[p]['rho']:g}" for p in law})) +
          "; eta " + ", ".join(sorted({f"{law[p]['eta']:.4f}" for p in law})))


if __name__ == "__main__":
    main(sys.argv[1], sys.argv[2])
