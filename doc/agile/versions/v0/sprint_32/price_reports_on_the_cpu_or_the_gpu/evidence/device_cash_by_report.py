"""Cash amounts of each captured report: the CPU against the GPU in double and in single precision.

Usage: device_cash_by_report.py <groups folder> <jobs listing>

The groups folder holds one folder per distinct input, with the runs cpu, dp and sp and a file
`job` that names the grid job. The jobs listing has lines `job|<id>|<party>|<report>|...`.
"""
import collections
import csv
import re
import sys
from pathlib import Path


def number(text):
    return 0.0 if text in ("", "#N/A") else float(text)


def rows(path):
    with path.open() as stream:
        return {(r["#TradeId"], r["Factor_1"], r["Factor_2"]): r for r in csv.DictReader(stream)}


def trade_types(portfolio):
    return dict(re.findall(r'<Trade id="([^"]+)">\s*<TradeType>([^<]+)', portfolio))


def main(groups, listing):
    names = {}
    for line in Path(listing).read_text().splitlines():
        field = line.split("|")
        if field[0] == "job":
            names[field[1]] = f"{field[2]} {field[3]}"
    out = []
    moved = collections.defaultdict(lambda: collections.defaultdict(set))
    totals = {}
    for group in Path(groups).iterdir():
        if not (group / "job").exists():
            continue
        portfolio = (group / "cpu/Input/portfolio.xml").read_text()
        types = trade_types(portfolio)
        currency = re.search(r'baseCurrency">([A-Z]{3})', (group / "cpu/Input/ore.xml").read_text()).group(1)
        name = names[(group / "job").read_text().strip()]
        book = (name.split()[0], len(types))
        totals[book] = collections.Counter(types.values())
        cpu = group / "cpu/Output/sensitivity.csv"
        for variant in ("dp", "sp"):
            npv = [group / v / "Output/npv.csv" for v in ("cpu", variant)]
            same_npv = "absent" if not npv[0].exists() else "same" if npv[0].read_bytes() == npv[1].read_bytes() else "checked by value"
            if not cpu.exists():
                out.append((name, currency, variant, same_npv, "no sensitivity.csv on any device"))
                continue
            a, b = rows(cpu), rows(group / variant / "Output/sensitivity.csv")
            if not a and not b:
                out.append((name, currency, variant, same_npv, "sensitivity.csv holds no rows on any device"))
                continue
            if variant == "sp":
                for key in a.keys() | b.keys():
                    if a.get(key) != b.get(key):
                        moved[book][types[key[0]]].add(key[0])
            for measure in ("Delta", "Gamma"):
                value = lambda table, key: number(table[key][measure]) if key in table else 0.0
                keys = a.keys() | b.keys()
                gap = {k: value(b, k) - value(a, k) for k in keys}
                gross = sum(abs(value(a, k)) for k in keys)
                if measure == "Gamma" and gross == 0:
                    continue
                worst = max(gap, key=lambda k: abs(gap[k]))
                changed = sum(map(abs, gap.values()))
                where = f"{types[worst[0]]} {worst[1]}" if changed else "-"
                out.append((name, currency, variant, same_npv,
                            f"{measure}: rows {len(a)}/{len(b)} | gross {gross:,.0f} | changed {changed:,.2f} | net {sum(gap.values()):,.2f}"
                            f" | largest {abs(gap[worst]):,.2f} {where} | {100 * changed / gross if gross else 0:.4f}%"))
    for line in sorted(out):
        print(" | ".join(line))
    print("\n# Trades whose single precision figures differ from the CPU in any run: the least number the card priced")
    for book, total in sorted(totals.items()):
        kinds = moved[book]
        print(f"{book[0]}, {book[1]} trades: {sum(map(len, kinds.values()))}: "
              + (", ".join(f"{kind} {len(ids)} of {total[kind]}" for kind, ids in sorted(kinds.items())) or "none"))


main(*sys.argv[1:])
