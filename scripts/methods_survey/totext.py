import sys, pathlib, subprocess, xml.etree.ElementTree as ET
def xlsx_text(f, maxrows=60):
    import zipfile, re
    z = zipfile.ZipFile(f); ns = "{http://schemas.openxmlformats.org/spreadsheetml/2006/main}"
    shared = []
    if "xl/sharedStrings.xml" in z.namelist():
        for si in ET.fromstring(z.read("xl/sharedStrings.xml")).iter(ns + "si"):
            shared.append("".join(t.text or "" for t in si.iter(ns + "t")))
    out = []
    for name in sorted(n for n in z.namelist() if re.match(r"xl/worksheets/sheet\d+\.xml$", n)):
        out.append("--- " + name)
        for i, row in enumerate(ET.fromstring(z.read(name)).iter(ns + "row")):
            if i >= maxrows: out.append("[...truncated]"); break
            cells = []
            for c in row.iter(ns + "c"):
                v = c.find(ns + "v"); val = v.text if v is not None else ""
                if c.get("t") == "s" and val: val = shared[int(val)]
                elif c.get("t") == "inlineStr": val = "".join(t.text or "" for t in c.iter(ns + "t"))
                cells.append(val or "")
            out.append("\t".join(cells))
    return "\n".join(out)
def txt(e): return " ".join("".join(e.itertext()).split())
for d in map(pathlib.Path, sys.argv[1:]):
    if not (d / "full.xml").exists(): continue  # fetch failed for this paper; fetch_xml.py retries it
    root = ET.parse(d / "full.xml").getroot()
    out = []
    t = root.find(".//article-title"); out.append("# " + (txt(t) if t is not None else d.name))
    ab = root.find(".//abstract")
    if ab is not None: out.append("## Abstract\n" + txt(ab))
    def walk(sec, lvl):
        title = sec.find("title")
        out.append("#" * lvl + " " + (txt(title) if title is not None else ""))
        for ch in sec:
            if ch.tag == "sec": walk(ch, min(lvl + 1, 6))
            elif ch.tag in ("p", "list", "table-wrap", "disp-quote", "fig"):
                out.append(txt(ch))
    for part in ("body", "back"):
        p = root.find(part)
        if p is None: continue
        for ch in p:
            if ch.tag == "sec": walk(ch, 2)
            elif ch.tag == "p": out.append(txt(ch))
            elif ch.tag in ("ack", "notes", "fn-group"): out.append("## " + ch.tag + "\n" + txt(ch))
            elif ch.tag == "ref-list":
                out.append("## References")
                for i, r in enumerate(ch.iter("ref"), 1): out.append(f"[{i}] " + txt(r)[:300])
    (d / "paper.txt").write_text("\n\n".join(out), encoding="utf-8")  # MAINT-EXEMPT: stdlib-only offline script; rewritten from full.xml on every run
    s = []
    # supp.partial/ = a fetch that had a failed file; use what did download rather than nothing
    sdir = next((x for x in (d / "supp", d / "supp.partial") if x.is_dir()), None)
    for f in (sorted(sdir.iterdir()) if sdir else []):
        if f.suffix.lower() == ".pdf":
            r = subprocess.run(["pdftotext", "-layout", str(f), "-"], capture_output=True, text=True)
            note = "" if r.returncode == 0 else f"[pdftotext failed, exit {r.returncode}]\n"
            s.append(f"===== {f.name} =====\n" + note + r.stdout)
        elif f.suffix.lower() == ".docx":
            import zipfile, re
            try: x = zipfile.ZipFile(f).read("word/document.xml").decode("utf8", "ignore")
            except (zipfile.BadZipFile, KeyError) as e:
                s.append(f"===== {f.name} =====\n[docx unreadable: {type(e).__name__}]"); continue
            s.append(f"===== {f.name} =====\n" + re.sub(r"<[^>]+>", " ", x.replace("</w:p>", "\n")))
        elif f.suffix.lower() == ".xlsx":
            s.append(f"===== {f.name} =====\n" + xlsx_text(f))
    (d / "supp.txt").write_text("\n\n".join(s), encoding="utf-8")  # MAINT-EXEMPT: stdlib-only offline script; rewritten from supp/ on every run
    if len(sys.argv) < 40: print(d.name, "paper words", len((d/"paper.txt").read_text(encoding="utf-8").split()), "supp words", len((d/"supp.txt").read_text(encoding="utf-8").split()))
