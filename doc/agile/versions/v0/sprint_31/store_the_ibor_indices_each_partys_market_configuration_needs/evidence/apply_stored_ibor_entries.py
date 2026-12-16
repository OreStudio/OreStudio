"""Usage: python3 apply_stored_ibor_entries.py <run package dir> <company code, such as acme_uk>

Apply the stored IBOR forwarding entries of a party to a run package, and build each
target curve the curve configuration lacks from the published discount factors, as
name_forwarding_curves does. It restates that logic in Python as it stood on 16 December 2026, so it
is a snapshot of the change it proves, not a second implementation to keep in step."""
import json
import os
import re
import subprocess
import sys

pkg, company = sys.argv[1], sys.argv[2]
root = os.path.join(subprocess.check_output(["git", "rev-parse", "--show-toplevel"], text=True).strip(),
                    "projects/ores.seeder/datasets/acme_corporation/")
cols = {c["id"]: c for c in json.load(open(root + "todays_market_collections.json"))}
entries = [e for e in json.load(open(root + "todays_market_entries.json"))
           if e["company_code"] == company
           and cols[e["todays_market_collection_id"]]["collection"] == "IndexForwardingCurves"]
tm_p, cc_p, md_p = (f"{pkg}/Input/{n}" for n in ("todaysmarket.xml", "curveconfig.xml", "market.txt"))
tm, cc, md = open(tm_p).read(), open(cc_p).read(), open(md_p).read()
conv = open(f"{pkg}/Input/conventions.xml").read()
def zero(ccy):
    for i in (f"{ccy}-ZERO-TENOR-BASED", "CCY-ZERO-CONVENTIONS-TENOR-BASED"):
        if f"<Id>{i}</Id>" in conv:
            return i
    raise SystemExit(f"no zero convention for {ccy}")
present = set(re.findall(r'<Index name="([^"]+)"', tm))
built = set(re.findall(r"<CurveId>([^<]+)</CurveId>", cc))
quotes = {}
for line in md.splitlines():
    f = line.split()
    if len(f) >= 2 and f[1].startswith("DISCOUNT/RATE/") and f[1].count("/") == 4:
        quotes.setdefault(f[1].split("/")[3], set()).add(f[1])
add_idx, add_yc = "", ""
for e in entries:
    name, target = e["key_value"], e["target"]
    if name not in present:
        add_idx += f'<Index name="{name}">{target}</Index>'
    cid, ccy = target.split("/")[2], target.split("/")[1]
    if cid not in built and cid in quotes:
        q = "".join(f"<Quote>{k}</Quote>" for k in sorted(quotes[cid]))
        add_yc += (f"<YieldCurve><CurveId>{cid}</CurveId><CurveDescription>{cid}</CurveDescription>"
                   f"<Currency>{ccy}</Currency><DiscountCurve/><Segments><Direct><Type>Discount</Type>"
                   f"<Quotes>{q}</Quotes><Conventions>{zero(ccy)}</Conventions>"
                   "</Direct></Segments><InterpolationVariable>Discount</InterpolationVariable>"
                   "<InterpolationMethod>LogLinear</InterpolationMethod>"
                   "<YieldCurveDayCounter>A365</YieldCurveDayCounter><Tolerance>1e-12</Tolerance>"
                   "</YieldCurve>")
        built.add(cid)
tm = re.sub(r'(<IndexForwardingCurves id="default">)', r"\1" + add_idx.replace("\\", "\\\\"), tm, count=1)
cc = cc.replace("</YieldCurves>", add_yc + "</YieldCurves>", 1)
open(tm_p, "w").write(tm); open(cc_p, "w").write(cc)
print(f"added {add_idx.count('<Index')} index entries and {add_yc.count('<YieldCurve>')} yield curves")
