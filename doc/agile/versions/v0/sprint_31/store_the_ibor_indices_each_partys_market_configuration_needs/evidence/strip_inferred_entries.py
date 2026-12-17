"""Usage: python3 strip_inferred_entries.py <run package dir>

Remove from a run package what the run assembly inferred from the portfolio before
16 December 2026: each IndexForwardingCurves entry and each yield curve built from a
published curve, so that only the configuration the run was authored with remains.
Then apply_stored_ibor_entries.py and apply_stored_reference_curves.py add what the
stored configuration supplies."""
import re
import sys

inp = f"{sys.argv[1]}/Input"
tm, cc, md = (open(f"{inp}/{n}").read() for n in ("todaysmarket.xml", "curveconfig.xml", "market.txt"))
published = {line.split()[1].split("/")[3] for line in md.splitlines()
             if len(line.split()) >= 2 and line.split()[1].startswith("DISCOUNT/RATE/")
             and line.split()[1].count("/") == 4}
inferred = [n for n, t in re.findall(r'<Index name="([^"]+)">Yield/[A-Z]{3}/([^<]+)</Index>', tm)
            if t in published]
for name in inferred:
    tm = re.sub(r'<Index name="%s">[^<]*</Index>' % re.escape(name), "", tm)
removed = 0
for cid in published:
    cc, n = re.subn(r"<YieldCurve>\s*<CurveId>%s</CurveId>.*?</YieldCurve>\s*" % re.escape(cid), "", cc, flags=re.S)
    removed += n
open(f"{inp}/todaysmarket.xml", "w").write(tm)
open(f"{inp}/curveconfig.xml", "w").write(cc)
print(f"stripped {len(inferred)} inferred index entries and {removed} published curves")
