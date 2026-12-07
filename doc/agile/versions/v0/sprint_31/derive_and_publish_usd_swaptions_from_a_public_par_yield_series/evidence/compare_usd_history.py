"""Compares the USD par yields the store holds with the Fed's own series.

Usage: python3 -I compare_usd_history.py <dir>

<dir>/db_usd.csv holds one line a stored fixing, as term,date,value, exported with
  compass sql -- -At -F, -c "<the select of the source ustreasury-par-yield>" -o <dir>/db_usd.csv
<dir>/fred/<series>.csv holds each of the Fed's eleven series, as its fredgraph.csv
address returns it. The store states a rate as a fraction and the Fed in percent.
"""
import csv, sys, datetime as dt
from decimal import Decimal
root = sys.argv[1]
tenor = {"DGS1MO":"1M","DGS3MO":"3M","DGS6MO":"6M","DGS1":"1Y","DGS2":"2Y","DGS3":"3Y","DGS5":"5Y","DGS7":"7Y","DGS10":"10Y","DGS20":"20Y","DGS30":"30Y"}
db = {}
for t, d, v in csv.reader(open(f"{root}/db_usd.csv")):
    db[(t, d)] = Decimal(v)
start = min(d for _, d in db)
ref = {}
for sid, t in tenor.items():
    rows = list(csv.reader(open(f"{root}/fred/{sid}.csv")))[1:]
    for d, v in rows:
        if v in ("", ".") or d < start:
            continue
        ref[(t, d)] = Decimal(v) / 100
missing = sorted(set(ref) - set(db)); extra = sorted(set(db) - set(ref))
diff = [(k, db[k], ref[k]) for k in ref if k in db and db[k] != ref[k]]
print("window start", start, "db", len(db), "fed", len(ref))
print("missing in store", len(missing), missing[:5])
print("extra in store", len(extra), extra[:5])
print("value differences", len(diff), diff[:5])
print("non-positive", sum(1 for v in db.values() if v <= 0), "min", min(db.values()), "max", max(db.values()))
weekend = [k for k in db if dt.date.fromisoformat(k[1]).weekday() >= 5]
print("weekend fixings", len(weekend))
for t in tenor.values():
    ds = sorted(dt.date.fromisoformat(d) for tt, d in db if tt == t)
    gaps = [(a, b) for a, b in zip(ds, ds[1:]) if (b - a).days > 5]
    vals = [db[(t, d.isoformat())] for d in ds]
    big = max(abs(b - a) for a, b in zip(vals, vals[1:]))
    print(t, len(ds), ds[0], ds[-1], "gaps>5d", [(str(a), str(b)) for a, b in gaps], "largest daily move", big)
