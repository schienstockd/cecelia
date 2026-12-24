"""Stage 3: check every stage-2 quote against its batch, normalise values, tally, compare with validation.

Usage: python3 -I scripts/aggregate.py   (from methods-mining-work/)
Writes out/values.csv (one row per paper x field, with the quote) and out/summary.json; prints tables.
"""
import json, re, csv, pathlib, collections, statistics

def norm(s): return re.sub(r"\s+", " ", s or "").strip().lower()
def num(s):
    m = re.search(r"(\d+(?:\.\d+)?)", (s or "").replace(",", "."))
    return float(m.group(1)) if m else None

BATCH = {p.stem: norm(p.read_text(encoding="utf-8")) for p in pathlib.Path("batches").glob("*.txt")}
CLASS = {r["pmcid"]: r["stratum"] for r in json.load(open("corpus/classified.json", encoding="utf-8"))}

def family(name, table):
    n = norm(name)
    for fam, pat in table:
        if re.search(pat, n): return fam
    return "other" if n else None

SEG = [("mesmer/deepcell", r"mesmer|deepcell"), ("cellpose", r"cellpose"), ("stardist", r"stardist"),
       ("ilastik+cellprofiler", r"ilastik"), ("cellprofiler", r"cellprofiler"), ("qupath", r"qupath"),
       ("steinbock", r"steinbock"), ("mcmicro", r"mcmicro|s3segmenter|unmicst"), ("inform", r"inform"),
       ("halo", r"\bhalo\b"), ("cellseg", r"cellseg"), ("akoya/codex processor", r"codex (processor|uploader)|akoya|phenocycler"),
       ("imaris", r"imaris"), ("watershed/threshold", r"watershed|threshold")]
CLU = [("phenograph", r"phenograph"), ("leiden", r"leiden"), ("louvain", r"louvain"), ("flowsom", r"flowsom"),
       ("k-means", r"k-?means"), ("hierarchical", r"hierarch"), ("scanpy/seurat", r"scanpy|seurat"),
       ("gmm", r"gaussian mixture|gmm")]
TRK = [("imaris", r"imaris"), ("trackmate", r"trackmate"), ("manual", r"manual"), ("volocity", r"volocity"),
       ("icy", r"\bicy\b"), ("arivis", r"arivis"), ("custom/other", r".")]
BAT = [("harmony", r"harmony"), ("combat", r"combat"), ("none_stated", r"none_stated"), ("scvi", r"scvi"),
       ("cytonorm", r"cytonorm")]

def to_um(s):
    v = num(s); n = norm(s)
    if v is None: return None, None
    if re.search(r"px|pixel", n): return v, "px"
    if re.search(r"µm|μm|um\b|micron", n): return v, "um"
    return v, "?"

def to_seconds(s):
    n = norm(s); v = num(s)
    if v is None: return None
    if re.search(r"\bh\b|hour", n): return v * 3600
    if re.search(r"min", n): return v * 60
    if re.search(r"\bms\b", n): return v / 1000
    return v  # seconds (s, sec, second) or bare number

def min_track(s):
    n = norm(s); v = num(re.sub(r"\bfive\b", "5", re.sub(r"\bten\b", "10", re.sub(r"\bfour\b", "4", n))))
    if v is None: return None
    unit = "frames" if re.search(r"frame|time ?point|timeframe|consecutive|sequence", n) else ("min" if re.search(r"min", n) else ("s" if re.search(r"\bs\b|sec", n) else "?"))
    return f"{v:g} {unit}"

def rows():
    out = []
    for p in sorted(pathlib.Path("stage2").glob("*.jsonl")):
        for line in open(p, encoding="utf-8"):
            if line.strip(): out.append(json.loads(line))
    return out

def checked(r, field, batch_text):
    """Return the field dict if its quote is in the batch text, else None (and count a failure)."""
    v = r.get(field)
    if not isinstance(v, dict): return None, False
    ev = v.get("ev") or ""
    has_value = any(x not in (None, "", [], "none_stated") for k, x in v.items() if k != "ev")
    if not has_value: return None, False
    if not ev or norm(ev) not in batch_text: return None, True
    return v, False

def flatten(r, src_text):
    """One dict of normalised values per paper, quote-checked."""
    st = CLASS.get(r["pmcid"], "?"); out = {"pmcid": r["pmcid"], "stratum": st, "in_scope": r.get("in_scope")}
    bad = []
    def g(field):
        v, failed = checked(r, field, src_text)
        if failed: bad.append(field)
        return v
    if st == "intravital":
        v = g("tool");           out["tool"] = family(v["name"], TRK) if v else None
        v = g("max_link");       out["max_link"] = ("%g %s" % to_um(v["value"])) if v and to_um(v["value"])[0] is not None else (v["value"] if v else None)
        v = g("gap");            out["gap_frames"] = num(v["value"]) if v else None
        v = g("min_track");      out["min_track"] = min_track(v["value"]) if v else None
        v = g("frame_interval"); out["frame_interval_s"] = to_seconds(v["value"]) if v else None
        v = g("contact");        out["contact"] = (v.get("distance") or "") + (" | min " + v["min_duration"] if v and v.get("min_duration") else "") if v else None
        v = g("arrest");         out["arrest"] = v["definition"] if v else None
        v = g("unit");           out["unit"] = v["kind"] if v else None
        v = g("drift");          out["drift"] = "stated" if v else None
    else:
        v = g("transform")
        out["transform"] = v["kind"] if v and v.get("kind") != "none_stated" else None
        out["cofactor"] = num(v.get("cofactor")) if v and v.get("cofactor") else None
        out["then"] = ",".join(sorted(set(x.split(":")[0] for x in (v.get("then") or [])))) if v else None
        v = g("segmentation")
        out["seg_tool"] = family(v.get("tool"), SEG) if v and v.get("tool") else None
        out["seg_mode"] = v.get("mode") if v else None
        out["expansion"] = ("%g %s" % to_um(v["expansion"])) if v and v.get("expansion") and to_um(v["expansion"])[0] is not None else None
        v = g("phenotyping")
        out["pheno_kind"] = v.get("kind") if v else None
        out["pheno_algo"] = family(v.get("algorithm"), CLU) if v and v.get("algorithm") else None
        v = g("neighbourhood")
        out["neigh_kind"] = v.get("kind") if v else None
        d = to_um(v.get("distance")) if v and v.get("distance") else (None, None)
        out["neigh_dist"] = ("%g %s" % d) if d[0] is not None else None
        out["neigh_k"] = num(v.get("k")) if v and v.get("k") else None
        v = g("batch_correction")
        out["batch_corr"] = family(v.get("kind"), BAT) if v else None
        v = g("unit")
        out["unit"] = v.get("kind") if v else None
    out["quote_failures"] = ",".join(bad)
    return out

def tally(flat, fields):
    res = {}
    for f in fields:
        vals = [r[f] for r in flat if r.get(f) not in (None, "")]
        c = collections.Counter(vals)
        top = c.most_common(1)[0] if c else (None, 0)
        res[f] = {"n_stated": len(vals), "n_papers": len(flat), "top": top[0], "top_share": round(top[1] / len(vals), 2) if vals else None,
                  "counts": c.most_common(10)}
    return res

def main():
    pathlib.Path("out").mkdir(exist_ok=True)
    R = rows()
    flat = []
    for r in R:
        flat.append(flatten(r, BATCH.get(r.get("batch"), "")))
    with open("out/values.csv", "w", newline="", encoding="utf-8") as fh:
        keys = sorted({k for r in flat for k in r})
        w = csv.DictWriter(fh, fieldnames=keys); w.writeheader(); w.writerows(flat)
    fails = sum(bool(r["quote_failures"]) for r in flat)
    print(f"papers {len(flat)}; papers with >=1 quote not found in batch (value dropped): {fails}")
    iv = [r for r in flat if r["stratum"] == "intravital" and r["in_scope"] is not False]
    mx = [r for r in flat if r["stratum"] != "intravital" and r["in_scope"] is not False]
    print("in-scope or unclear: intravital", len(iv), "multiplex", len(mx),
          "| excluded:", collections.Counter(r["stratum"] for r in flat if r["in_scope"] is False))
    summ = {"intravital": tally(iv, ["tool", "max_link", "gap_frames", "min_track", "frame_interval_s", "contact", "arrest", "unit", "drift"]),
            "multiplex": tally(mx, ["transform", "cofactor", "then", "seg_tool", "seg_mode", "expansion", "pheno_kind", "pheno_algo",
                                    "neigh_kind", "neigh_dist", "neigh_k", "batch_corr", "unit"])}
    for plat in ("mx_phenocycler", "mx_imc"):
        sub = [r for r in mx if r["stratum"] == plat]
        summ[plat] = tally(sub, ["transform", "cofactor", "seg_tool", "seg_mode", "expansion", "pheno_kind", "pheno_algo", "neigh_kind", "neigh_dist", "batch_corr", "unit"])
    fi = [r["frame_interval_s"] for r in iv if r.get("frame_interval_s")]
    if fi: summ["intravital"]["frame_interval_s"]["median"] = statistics.median(fi)
    json.dump(summ, open("out/summary.json", "w", encoding="utf-8"), indent=1, default=str)
    for grp, t in summ.items():
        print(f"\n== {grp}")
        for f, v in t.items():
            print(f"  {f:16s} stated {v['n_stated']:3d}/{v['n_papers']:3d} top={v['top']} ({v['top_share']}) {v['counts'][:6]}")
    validate(flat)

def validate(flat):
    vfiles = sorted(pathlib.Path("validation").glob("v*.jsonl"))
    if not vfiles: return
    src = {}
    for p in vfiles:
        for line in open(p, encoding="utf-8"):
            if not line.strip(): continue
            r = json.loads(line); pid = r["pmcid"]; d = pathlib.Path("corpus") / pid
            text = norm((d / "paper.txt").read_text(encoding="utf-8") + " " + ((d / "supp.txt").read_text(encoding="utf-8") if (d / "supp.txt").exists() else ""))
            src[pid] = flatten(r, text)
    s2 = {r["pmcid"]: r for r in flat}
    agg = collections.Counter(); per_field = collections.defaultdict(collections.Counter); rows_out = []
    for pid, v in src.items():
        s = s2.get(pid)
        if not s: continue
        for f in v:
            if f in ("pmcid", "stratum", "quote_failures"): continue
            a, b = s.get(f), v.get(f)
            if f == "in_scope": cat = "agree" if a == b else ("unclear_vs_call" if a is None or b is None else "disagree")
            elif a in (None, "") and b in (None, ""): cat = "both_null"
            elif a in (None, "") : cat = "missed_by_snippets"
            elif b in (None, ""): cat = "extra_in_snippets"
            else: cat = "agree" if str(a).lower() == str(b).lower() else "differ"
            agg[cat] += 1; per_field[f][cat] += 1
            if cat not in ("both_null", "agree"): rows_out.append((pid, f, a, b, cat))
    print("\n== validation (16 papers, snippets vs whole paper):", dict(agg))
    for f, c in per_field.items(): print(f"  {f:16s} {dict(c)}")
    json.dump({"overall": agg, "per_field": per_field, "disagreements": rows_out}, open("out/validation.json", "w", encoding="utf-8"), indent=1, default=str)

if __name__ == "__main__":
    main()
