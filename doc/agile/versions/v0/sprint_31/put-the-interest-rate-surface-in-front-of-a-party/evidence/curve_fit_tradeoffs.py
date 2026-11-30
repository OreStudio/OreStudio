import math, sys, importlib.util
spec = importlib.util.spec_from_file_location("f", sys.argv[1]); f = importlib.util.module_from_spec(spec); spec.loader.exec_module(f)
series = f.window(f.load(sys.argv[2]), 10)
vols = {f.TERMS[t]: f.realised(series[t]) for t in f.TERMS if t in series}
level = sum(series["2Y"].values()) / len(series["2Y"])
for label, terms in (("1Y-30Y", vols), ("2Y-30Y", {t: v for t, v in vols.items() if t >= 2})):
    for shift in (0.0067, 0.01, 0.02, 0.03, 0.05, 0.08):
        for floor in (0.01, 0.02):
            k, s, rmse = f.fit(terms, level + shift, floor)
            fitted = {t: s * math.sqrt(level + shift) * f.loading(k, s, t) / t for t in vols}
            print(f"{label} shift={shift:.4f} floor={floor} kappa={k:.4f} sigma={s:.5f} rmse={rmse*1e4:5.1f}bp  "
                  + " ".join(f"{t}Y {fitted[t]*1e4:.0f}/{vols[t]*1e4:.0f}" for t in sorted(vols)))
