"""Daily log returns of the Federal Reserve H.10 pairs, in each pair's market convention.

Reads the archived H.10 pages (external/fed_h10/pages.zip) and writes one file per pair,
<BASE><QUOTE>.txt, one return a line, oldest first. A day with no rate (ND) is skipped, so a
return spans the gap to the previous rate. H.10 quotes EUR, GBP, AUD and NZD as dollars per
unit and the others as units per dollar, which is each pair's market convention.

Usage: python3 h10_returns.py <pages.zip> <output directory>
"""
import math
import re
import sys
import zipfile
from pathlib import Path

PAIRS = {
    "eu": "EURUSD", "uk": "GBPUSD", "al": "AUDUSD", "nz": "NZDUSD",
    "sz": "USDCHF", "ja": "USDJPY", "ca": "USDCAD", "sd": "USDSEK",
    "dn": "USDDKK", "no": "USDNOK", "sf": "USDZAR", "mx": "USDMXN", "in": "USDINR",
}
ROW = re.compile(r'<th id="r1" headers="a1">\s*([0-9A-Z-]+)\s*</th>\s*<td[^>]*>\s*([^<\s]+)\s*</td>')


def main(archive: str, out: str) -> None:
    Path(out).mkdir(parents=True, exist_ok=True)
    with zipfile.ZipFile(archive) as z:
        for code, pair in PAIRS.items():
            page = z.read(f"dat00_{code}.htm").decode("latin-1")
            rates = []
            for date, text in ROW.findall(page):
                try:
                    value = float(text)
                except ValueError:
                    continue
                if value > 0.0:
                    rates.append((date, value))
            returns = [math.log(b / a) for (_, a), (_, b) in zip(rates, rates[1:])]
            Path(out, f"{pair}.txt").write_text("\n".join(f"{r:.12g}" for r in returns) + "\n")
            print(f"{pair} {len(returns)} returns {rates[0][0]} to {rates[-1][0]}")


if __name__ == "__main__":
    main(sys.argv[1], sys.argv[2])
