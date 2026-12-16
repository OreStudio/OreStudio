"""Usage: python3 apply_stored_reference_curves.py <run package dir> <company code, such as acme_us>

Apply a party's stored YieldCurves entries to a run package, as the run assembly does once
the stored configuration holds them: build each target curve the curve configuration lacks
from the published discount factors, bind the collection, drop an index entry the portfolio
inferred for a curve that is no index, and write each bond reference that names a stored
curve's discount series as the curve's name. Run apply_stored_ibor_entries.py first."""
import json, os, re, subprocess, sys

pkg, company = sys.argv[1], sys.argv[2]
root = os.path.join(subprocess.check_output(["git", "rev-parse", "--show-toplevel"], text=True).strip(),
                    "projects/ores.seeder/datasets/acme_corporation/")
cols = {c["id"]: c for c in json.load(open(root + "todays_market_collections.json"))}
entries = [e for e in json.load(open(root + "todays_market_entries.json"))
           if e["company_code"] == company
           and cols[e["todays_market_collection_id"]]["collection"] == "YieldCurves"]
inp = f"{pkg}/Input"
tm, cc, md = (open(f"{inp}/{n}").read() for n in ("todaysmarket.xml", "curveconfig.xml", "market.txt"))
pf, conv = open(f"{inp}/portfolio.xml").read(), open(f"{inp}/conventions.xml").read()

def zero(ccy):
    for i in (f"{ccy}-ZERO-TENOR-BASED", "CCY-ZERO-CONVENTIONS-TENOR-BASED"):
        if f"<Id>{i}</Id>" in conv:
            return i
    raise SystemExit(f"no zero convention for {ccy}")

quotes = {}
for line in md.splitlines():
    f = line.split()
    if len(f) >= 2 and f[1].startswith("DISCOUNT/RATE/") and f[1].count("/") == 4:
        quotes.setdefault(f[1].split("/")[3], set()).add(f[1])
built = set(re.findall(r"<CurveId>([^<]+)</CurveId>", cc))
names, curves, rewritten = "", "", 0
for e in entries:
    name, target = e["key_value"], e["target"]
    ccy, cid = target.split("/")[1], target.split("/")[2]
    names += f'<YieldCurve name="{name}">{target}</YieldCurve>'
    tm = tm.replace(f'<Index name="{name}">{target}</Index>', "")
    if cid not in built and cid in quotes:
        q = "".join(f"<Quote>{k}</Quote>" for k in sorted(quotes[cid]))
        curves += (f"<YieldCurve><CurveId>{cid}</CurveId><CurveDescription>{cid}</CurveDescription>"
                   f"<Currency>{ccy}</Currency><DiscountCurve/><Segments><Direct><Type>Discount</Type>"
                   f"<Quotes>{q}</Quotes><Conventions>{zero(ccy)}</Conventions></Direct></Segments>"
                   "<InterpolationVariable>Discount</InterpolationVariable>"
                   "<InterpolationMethod>LogLinear</InterpolationMethod>"
                   "<YieldCurveDayCounter>A365</YieldCurveDayCounter><Tolerance>1e-12</Tolerance>"
                   "</YieldCurve>")
        built.add(cid)
    uri = f"oresmd://ir/{ccy}?type=series&amp;instrument=discount&amp;quote=rate&amp;curve_id={cid}"
    rewritten += pf.count(uri)
    pf = pf.replace(uri, name)
tm = tm.replace("</IndexForwardingCurvesId>", "</IndexForwardingCurvesId><YieldCurvesId>default</YieldCurvesId>", 1)
tm = tm.replace("</TodaysMarket>", f'<YieldCurves id="default">{names}</YieldCurves></TodaysMarket>', 1)
cc = cc.replace("</YieldCurves>", curves + "</YieldCurves>", 1)
for n, t in (("todaysmarket.xml", tm), ("curveconfig.xml", cc), ("portfolio.xml", pf)):
    open(f"{inp}/{n}", "w").write(t)
print(f"{len(entries)} yield curve entries, {curves.count('<CurveId>')} curves built, {rewritten} references rewritten")
