"""Stage 1a: per-paper platform counts and a coarse stratum, from the full text (no LLM)."""
import json, re, pathlib, collections
C = pathlib.Path("corpus"); cand = json.load(open("corpus/candidates.json", encoding="utf-8"))
PAT = {
 "phenocycler": r"phenocycler|\bcodex\b|co-detection by indexing",
 "imc": r"imaging mass cytometry|hyperion|\bimc\b",
 "mibi": r"\bmibi\b|multiplexed ion beam",
 "cycif": r"cycif|cyclic immunofluorescence",
 "opal": r"\bopal\b|vectra|polaris|inform software|\binform\b",
 "intravital": r"intravital|two-photon|multiphoton|2-photon",
 "tracking": r"\btrack(s|ed|ing)?\b",
}
rows = []
for pmcid, strata in sorted(cand.items()):
    f = C / pmcid / "paper.txt"
    if not f.exists(): continue
    t = f.read_text(encoding="utf-8").lower()
    # methods-ish text only: cut the reference list
    t = t.split("\n## references")[0]
    n = {k: len(re.findall(v, t)) for k, v in PAT.items()}
    mx = {k: n[k] for k in ("phenocycler", "imc", "mibi", "cycif", "opal")}
    top = max(mx, key=mx.get)
    if "iv" in strata and n["intravital"] >= 2 and n["tracking"] >= 3: stratum = "intravital"
    elif mx[top] >= 3: stratum = "mx_" + top
    else: stratum = "unclear"
    rows.append({"pmcid": pmcid, "query": strata, "stratum": stratum, **n})
json.dump(rows, open("corpus/classified.json", "w", encoding="utf-8"), indent=0)
print(collections.Counter(r["stratum"] for r in rows))
print("by query:", {q: collections.Counter(r["stratum"] for r in rows if q in r["query"]) for q in ("iv", "mx", "pc")})
