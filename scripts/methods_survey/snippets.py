"""Stage 1b: per paper, pull the sentences that could answer each fixed question (no LLM).

Searches the methods sections of paper.txt (headings with method/statist/procedure/analysis/...)
plus the whole supp.txt. One sentence of context before each hit. Capped per question.
Output: snippets/<PMCID>.json  {"stratum", "questions": {qid: [snippet, ...]}, "n_chars"}
"""
import json, re, pathlib, collections

QUESTIONS = {
    "multiplex": {
        "M_transform": r"arcsinh|asinh|inverse hyperbolic|cofactor|log[- ]?(2|10)?[- ]?transform|log1p|z-?scor|percentile|min[- ]?max|normali[sz]",
        "M_expand": r"expan(d|ded|ding|sion)\b|dilat(e|ed|ion)|whole[- ]cell|cytoplasm(ic)? (ring|mask)|membrane (segmentation|channel)",
        "M_segtool": r"mesmer|deepcell|cellpose|stardist|cellprofiler|qupath|ilastik|cellseg|steinbock|\bhalo\b|inform|mcmicro|watershed",
        "M_neigh": r"delaunay|nearest[- ]neighbou?r|\bk-?nn\b|radius|neighbou?rhood|spatial graph|voronoi|permutation",
        "M_pheno": r"phenograph|leiden|louvain|flowsom|k-?means|cluster(ed|ing)?\b|gating|\bgated\b|positivity threshold|astir|insitutype|cellassign|stellar|maps\b",
        "M_batch": r"harmony|combat|batch[- ](effect|correct)|\bscvi\b|cytonorm",
        "M_unit": r"each (dot|point|symbol|circle) (represents|is)|per (patient|sample|roi|core|image|region)\b|mixed[- ]effects?|random effect|pseudo-?replicat",
    },
    "intravital": {
        "I_tool": r"imaris|trackmate|\bicy\b|volocity|celltrackr|motilitylab|btrack|ultrack|arivis|manual(ly)? track",
        "I_link": r"max(imum|\.)? (linking )?distance|search radius|linking distance|distance between spots|max(imum|\.)? gap|gap (size|closing)|frame gap|autoregressive|brownian motion",
        "I_minlen": r"(minimum|min\.|at least|longer than|shorter than|more than|fewer than|less than|exceeding)[^.]{0,50}(track|time ?points?|frames|consecutive)|track (duration|length)s? (of|>|≥|greater|longer|shorter)",
        "I_frame": r"every \d+(\.\d+)? ?(s|sec|seconds|min|minutes)\b|(time|frame) interval|time ?resolution|frame rate|\d+(\.\d+)?[- ]?(s|sec|second|min|minute)[- ]intervals?|acquired every|temporal resolution",
        "I_contact": r"contact|interaction|conjugate|touching|arrest",
        "I_unit": r"each (dot|point|symbol|circle) (represents|is)|per (mouse|animal|movie|video|field)\b|pooled|mixed[- ]effects?|random effect|nested|pseudo-?replicat",
        "I_drift": r"drift|registration|motion correction|movement artifact|breathing",
    },
}
METHOD_HEAD = re.compile(r"method|statist|procedure|experimental|quantif|image analysis|data analysis|imaging|microscopy|star", re.I)
SENT = re.compile(r"(?<=[.;!?])\s+(?=[A-Z(\[])")
CAP = 3

def methods_text(paper: str) -> str:
    body = paper.split("\n## References")[0]
    keep, on = [], False
    for block in body.split("\n\n"):
        m = re.match(r"(#+) (.*)", block)
        if m:
            lvl, title = len(m.group(1)), m.group(2)
            if lvl <= 2: on = bool(METHOD_HEAD.search(title))
            elif METHOD_HEAD.search(title): on = True
            continue
        if on: keep.append(block)
    return "\n\n".join(keep) if len(" ".join(keep)) > 1500 else body

def extract(text: str, pat: str) -> list:
    out, seen = [], set()
    rx = re.compile(pat, re.I)
    for para in text.split("\n"):
        ss = SENT.split(para)
        for i, s in enumerate(ss):
            if rx.search(s):
                ctx = (ss[i - 1] + " ") if (i and len(s) < 200) else ""
                snip = re.sub(r"\s+", " ", ctx + s).strip()[:450]
                k = s[:120]
                if k not in seen:
                    seen.add(k); out.append(snip)
    return out[:CAP]

def main():
    rows = json.load(open("corpus/classified.json", encoding="utf-8"))
    keep = {"intravital": "intravital", "mx_phenocycler": "multiplex", "mx_imc": "multiplex",
            "mx_mibi": "multiplex", "mx_cycif": "multiplex"}
    outdir = pathlib.Path("snippets"); outdir.mkdir(exist_ok=True)
    tot = collections.Counter(); hits = collections.Counter()
    for r in rows:
        if r["stratum"] not in keep: continue
        d = pathlib.Path("corpus") / r["pmcid"]
        paper = (d / "paper.txt").read_text(encoding="utf-8")
        supp = (d / "supp.txt").read_text(encoding="utf-8") if (d / "supp.txt").exists() else ""
        text = methods_text(paper) + "\n\n" + supp
        qs = {q: extract(text, p) for q, p in QUESTIONS[keep[r["stratum"]]].items()}
        n = sum(len(s) for v in qs.values() for s in v)
        json.dump({"pmcid": r["pmcid"], "stratum": r["stratum"], "questions": qs, "n_chars": n},
                  open(outdir / f"{r['pmcid']}.json", "w", encoding="utf-8"), indent=1)
        tot[r["stratum"]] += n
        for q, v in qs.items(): hits[q] += bool(v)
    print("chars by stratum:", dict(tot), "total", sum(tot.values()))
    print("papers with >=1 snippet per question:", dict(hits))

if __name__ == "__main__":
    main()
