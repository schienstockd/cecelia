"""The key checked against its own pixels (docs/todo/SYNTHETIC_SCENARIOS_PLAN.md, Decision 7).

Each check returns a list of violations (empty = passes), so the generator can refuse to write a key that
fails one and the acceptance tests can print what failed. Labels are (T, Z, Y, X); a 2D movie is Z = 1.

- `split_objects`: every object is ONE face-connected component in every frame.
- `covered_nuclei`: no object's label covers another object's nucleus.
- `contacts_not_touching`: a planted contact touches (≤ 1 voxel between the labels) in every frame of it.
- `track_offsets`: track coordinates sit within `tol_um` of the label centroids (frames where the cell is
  clipped by the field edge are skipped: its visible centroid is not its centre).
"""
from __future__ import annotations

import numpy as np
from scipy import ndimage as ndi

_FULL = np.ones((3, 3, 3), bool)


def split_objects(labels: np.ndarray) -> list[dict]:
    out = []
    for t in range(labels.shape[0]):
        for i, sl in enumerate(ndi.find_objects(labels[t]), start=1):
            if sl is None:
                continue
            _, n = ndi.label(labels[t][sl] == i)
            if n != 1:
                out.append({"t": t, "id": i, "components": int(n)})
    return out


def covered_nuclei(labels: np.ndarray, nuclei: np.ndarray) -> list[dict]:
    m = (nuclei > 0) & (labels != nuclei) & (labels > 0)
    pairs = {}
    for t, n, l in zip(np.nonzero(m)[0], nuclei[m], labels[m]):
        key = (int(t), int(n), int(l))
        pairs[key] = pairs.get(key, 0) + 1
    return [{"t": t, "nucleus_of": n, "covered_by": l, "voxels": v} for (t, n, l), v in sorted(pairs.items())]


def touching(frame: np.ndarray, a: int, b: int) -> bool:
    """Some voxel is next to (or in) both labels: at most one voxel between them, 26-connected."""
    objs = ndi.find_objects(frame)
    if a > len(objs) or b > len(objs) or objs[a - 1] is None or objs[b - 1] is None:
        return False
    sa, sb = objs[a - 1], objs[b - 1]
    lo = [max(min(x.start, y.start) - 2, 0) for x, y in zip(sa, sb)]
    hi = [min(max(x.stop, y.stop) + 2, n) for x, y, n in zip(sa, sb, frame.shape)]
    sub = frame[tuple(slice(l, h) for l, h in zip(lo, hi))]
    da = ndi.binary_dilation(sub == a, _FULL)
    db = ndi.binary_dilation(sub == b, _FULL)
    return bool(np.any(da & db))


def contacts_not_touching(labels: np.ndarray, contacts: list[dict]) -> list[dict]:
    out = []
    for c in contacts:
        if not c.get("planted"):
            continue
        for t in range(c["first"], c["last"] + 1):
            if not touching(labels[t], c["cell"], c["partner"]):
                out.append({"t": t, "cell": c["cell"], "partner": c["partner"]})
    return out


def track_offsets(labels: np.ndarray, tracks: list[dict], voxel_um, tol_um: float = 0.5) -> list[dict]:
    """Rows need cell, t, z_um, y_um, x_um, clipped (image µm: drift included)."""
    voxel = np.asarray(voxel_um, float)
    by_t: dict[int, list[dict]] = {}
    for r in tracks:
        if not r.get("clipped"):
            by_t.setdefault(r["t"], []).append(r)
    out = []
    for t, rows in by_t.items():
        ids = [r["cell"] for r in rows]
        cents = ndi.center_of_mass(np.ones_like(labels[t], np.uint8), labels[t], ids)
        for r, c in zip(rows, cents):
            if not np.all(np.isfinite(c)):
                out.append({"t": t, "cell": r["cell"], "offset_um": None})
                continue
            d = float(np.linalg.norm(np.asarray(c) * voxel - [r["z_um"], r["y_um"], r["x_um"]]))
            if d > tol_um:
                out.append({"t": t, "cell": r["cell"], "offset_um": round(d, 3)})
    return out


def objects_in_plane(nuclei: np.ndarray, t: int, z: int, reach: int = 1) -> set[int]:
    """The key's answer for a 2D score on one z plane: every nucleus within `reach` planes of it, since
    the PSF carries a nucleus one plane away into this one. Scoring a plane against only the nuclei
    that cut it counts those as false positives."""
    lo, hi = max(z - reach, 0), min(z + reach + 1, nuclei.shape[1])
    ids = np.unique(nuclei[t, lo:hi])
    return {int(i) for i in ids if i}


def all_violations(labels, nuclei, key_image: dict) -> dict:
    return {"split_objects": split_objects(labels),
            "covered_nuclei": covered_nuclei(labels, nuclei) if nuclei is not None else [],
            "contacts_not_touching": contacts_not_touching(labels, key_image.get("planted_contacts", [])),
            "track_offsets": track_offsets(labels, key_image.get("tracks", []),
                                           key_image["voxel_size_um"])}
