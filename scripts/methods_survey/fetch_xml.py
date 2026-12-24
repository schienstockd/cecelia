"""Fetch PMC OA metadata + full-text XML (no supplements) for every candidate, in parallel."""
import json, os, sys, urllib.error, urllib.request, pathlib, concurrent.futures as cf
B = "https://pmc-oa-opendata.s3.amazonaws.com/"
OUT = pathlib.Path(sys.argv[1])
def get(u):
    with urllib.request.urlopen(u, timeout=60) as r: return r.read()
def one(pmcid):
    d = OUT / pmcid
    if (d / "full.xml").exists(): return pmcid, "cached"
    meta = None
    for v in range(6, 0, -1):
        try: meta = json.loads(get(f"{B}{pmcid}.{v}/{pmcid}.{v}.json")); break
        except urllib.error.HTTPError as e:
            if e.code not in (403, 404): return pmcid, f"error {e.code}"  # only "no such version" moves on
        except Exception as e:
            return pmcid, f"error {type(e).__name__}"  # timeout etc.: nothing written, a rerun retries
    if not meta: return pmcid, "no-oa-meta"
    d.mkdir(parents=True, exist_ok=True)
    (d / "meta.json").write_text(json.dumps(meta, indent=1), encoding="utf-8")  # MAINT-EXEMPT: stdlib-only offline script; full.xml, not meta.json, marks a finished paper
    u = B + meta["xml_url"].split("s3://pmc-oa-opendata/")[1].split("?")[0]
    try: data = get(u)
    except Exception as e: return pmcid, f"error {type(e).__name__}"  # no full.xml written; a rerun retries
    tmp = d / "full.xml.part"; tmp.write_bytes(data)
    os.replace(tmp, d / "full.xml")  # a present full.xml is always complete
    return pmcid, "ok"
ids = []
for k in ("iv", "mx", "pc"):
    for r in json.load(open(f"corpus/search_{k}.json", encoding="utf-8"))["resultList"]["result"]:
        if r.get("pmcid") and "review" not in r.get("pubType", "").lower(): ids.append((k, r["pmcid"]))
strata = {}
for k, p in ids: strata.setdefault(p, []).append(k)
json.dump(strata, open("corpus/candidates.json", "w", encoding="utf-8"), indent=0)
with cf.ThreadPoolExecutor(16) as ex:
    res = list(ex.map(lambda p: one(p), sorted(strata)))
from collections import Counter
print(len(strata), "unique candidates", Counter(s for _, s in res))
