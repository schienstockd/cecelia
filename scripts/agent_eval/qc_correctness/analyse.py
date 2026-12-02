import csv, sys, statistics as st
rows = []
for f in sys.argv[2:]: rows += list(csv.DictReader(open(f, encoding="utf-8")))
base = sys.argv[1]
d = {}
for r in rows: d.setdefault((r["image"], r["arm"]), {})[r["comp"]] = r
imgs = sorted({r["image"] for r in rows}); arms = list(dict.fromkeys(r["arm"] for r in rows))
qcset = lambda r: set(filter(None, r["qc"].split(";")))
print(f"{'arm':16} {'PQcyto':>7} {'PQnuc':>6} {'degr':>5} {'sens':>5} {'FA':>5}  findings fired")
pool = dict(tp=0, deg=0, fa=0, ok=0)
for a in arms:
    pc = [float(d[(i, a)]["cyto"]["pq"]) for i in imgs if (i, a) in d]
    pn = [float(d[(i, a)]["nuc"]["pq"]) for i in imgs if (i, a) in d]
    deg = hit = fa = ok = 0; fired = {}
    for i in imgs:
        if (i, a) not in d or (i, base) not in d: continue
        drop = max(float(d[(i, base)][c]["pq"]) - float(d[(i, a)][c]["pq"]) for c in ("cyto", "nuc"))
        new = qcset(d[(i, a)]["cyto"]) - qcset(d[(i, base)]["cyto"])
        for q in qcset(d[(i, a)]["cyto"]): fired[q] = fired.get(q, 0) + 1
        if drop > 0.2: deg += 1; hit += bool(new)
        else: ok += 1; fa += bool(new)
    sens = hit / deg if deg else float("nan"); far = fa / ok if ok else float("nan")
    print(f"{a:16} {st.mean(pc):7.3f} {st.mean(pn):6.3f} {deg:3}/{len(pc):<2} {sens:5.2f} {far:5.2f}  {fired}")
    if a.split("_m05")[0] in ("diam_small", "diam_large", "swap", "blur"):
        pool["tp"] += hit; pool["deg"] += deg; pool["fa"] += fa; pool["ok"] += ok
if pool["deg"]: print("POOLED subtle arms: sensitivity", round(pool["tp"]/pool["deg"], 2), f"({pool['tp']}/{pool['deg']})",
                      "false-alarm", round(pool["fa"]/max(pool["ok"],1), 2), f"({pool['fa']}/{pool['ok']})")
