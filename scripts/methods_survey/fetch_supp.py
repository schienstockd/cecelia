"""Fetch PDF/DOCX supplements (<25 MB, zips unpacked for pdf/docx) for the retained papers."""
import json, os, shutil, sys, urllib.request, pathlib, zipfile, io, concurrent.futures as cf
B = "https://pmc-oa-opendata.s3.amazonaws.com/"
KEEP = {"intravital", "mx_phenocycler", "mx_imc", "mx_mibi", "mx_cycif"}
rows = [r for r in json.load(open("corpus/classified.json", encoding="utf-8")) if r["stratum"] in KEEP]
def head_size(u):
    req = urllib.request.Request(u, method="HEAD")
    with urllib.request.urlopen(req, timeout=30) as r: return int(r.headers.get("Content-Length", 0))
def one(pmcid):
    d = pathlib.Path("corpus") / pmcid; final = d / "supp"
    if final.is_dir(): return "cached"
    sd = d / "supp.partial"  # renamed to supp/ only when every file is in
    shutil.rmtree(sd, ignore_errors=True); sd.mkdir()
    meta = json.loads((d / "meta.json").read_text(encoding="utf-8")); n = 0; failed = 0
    for m in meta.get("media_urls", []):
        u = B + m.split("s3://pmc-oa-opendata/")[1].split("?")[0]; name = u.rsplit("/", 1)[1]; low = name.lower()
        if not low.endswith((".pdf", ".docx", ".zip")): continue
        try:
            if head_size(u) > 25e6: continue
            data = urllib.request.urlopen(u, timeout=120).read()
        except Exception:
            failed += 1; continue  # a failed download keeps supp.partial/, so the next run retries
        if low.endswith(".zip"):
            try:
                z = zipfile.ZipFile(io.BytesIO(data))
                for zi in z.infolist():
                    zn = zi.filename.rsplit("/", 1)[-1]
                    if zn.lower().endswith((".pdf", ".docx")) and zi.file_size < 25e6 and zn:
                        (sd / zn).write_bytes(z.read(zi)); n += 1
            except Exception: failed += 1
        else:
            (sd / name).write_bytes(data); n += 1
    if failed: return f"incomplete ({failed} failed)"
    os.replace(sd, final)
    return n
with cf.ThreadPoolExecutor(12) as ex: res = list(ex.map(lambda r: one(r["pmcid"]), rows))
print(len(rows), "papers; supp files:", sum(x for x in res if isinstance(x, int)), "; papers with any:", sum(1 for x in res if isinstance(x, int) and x > 0),
      "; incomplete (rerun to retry):", sum(1 for x in res if isinstance(x, str) and x.startswith("incomplete")))
