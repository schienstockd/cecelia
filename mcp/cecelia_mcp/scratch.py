"""run_scratch's supervisor: the scratch kernel (`cecelia.scratch.kernel`) this MCP server owns — one
per Claude session, its stdin the lifeline (why it is this server's child and not the backend's:
docs/todo/AGENT_SCRATCH_PLAN.md → Decisions, 2). Started with `sys.executable` and this server's env, so
it imports `cecelia.*`, numpy, pandas and scanpy exactly as the plugin's `PYTHONPATH=mcp:python` does.

This is not a task runner (`run_py` in app/src/py_runner.jl launches those, from Julia): it is an
interactive kernel, spawned through the Python process-tree helpers (`popen_tree` / `kill_tree`).

One call at a time (a second is refused "busy"); a timeout interrupts the call (`interrupt`, POSIX) and kills
the kernel if that does not stop it within `INTERRUPT_GRACE_S`, or at once on Windows. Each call is
logged to `<scratch>/_calls.jsonl` with its code, so "too slow" can be told from "not wanted" and the
path to a promoted result can be read back while scratch lasts.

Scratch is a working folder, not a record: a session folder nothing has written to for `KEEP_DAYS` is
deleted when a kernel next starts on that project (`sweep_old_sessions`), and each deletion is a line in
`<project>/scratch/_swept.jsonl`. A result meant to last is kept with promote_scratch, in `analyses/`.
docs/todo/AGENT_SCRATCH_PLAN.md → Decisions, 4.
"""
from __future__ import annotations

import json
import os
import queue
import secrets
import shutil
import string
import subprocess
import sys
import threading
import time
from datetime import datetime
from pathlib import Path

from cecelia.effectiveness.proc_tree import interrupt, kill_tree, popen_tree
from cecelia.scratch.tripwire import WALK_BLIND_SPOT, changed_since

INTERRUPT_GRACE_S = 5.0
START_TIMEOUT_S = 180.0      # first imports (pandas, anndata) plus the project listing
CALLS_LOG = "_calls.jsonl"
KERNEL_LOG = "_kernel.log"   # the kernel's stderr outside a call (a crash at start lands here)
_ALPHABET = string.ascii_lowercase + string.digits
_MTIME_SLACK = 0.05          # s: file timestamps run on a coarser clock than time.time()
KEEP_DAYS = 30               # a session folder untouched this long is swept
SWEPT_LOG = "_swept.jsonl"   # in <project>/scratch/: one line per swept session folder
#: On every reply that returned something or wrote a file: a scratch number is not a result until kept.
# What a Workbench Scratch unit can show (`Cecelia.SCRATCH_SHOWN_EXT`, app/src/tasks/kept_analysis.jl).
SHOWABLE_EXT = (".png", ".svg", ".jpg", ".jpeg", ".csv", ".tsv", ".plot.json")
SHOW_HINT = ('to show the user a figure, table or save_plot spec, add_to_canvas with {"plot": "scratch", "file": <path>}: '
             "it appears on their Workbench as Scratch, not kept. To compare segmentations, segment the same image "
             "into a named segmentation (run_task) and draw them with gate_plot `overlays`")
# On a call that made labels and drew none (`cecelia.scratch.label_watch`).
LABELS_HINT = ("this call made labels the user has not seen: show them in their viewer with show_layer(image, labels, bounds, "
               "name=…), each variant under its own name, before you report which settings are best. To try a "
               "segmentation task's settings, preview_task runs it on a region and shows the result itself")

NOT_KEPT = (f"no: an export drops scratch and it is deleted after {KEEP_DAYS} days; before you report a number "
            "from this call, promote_scratch the code that made it")


def new_session_id() -> str:
    """`YYYYMMDD-HHMM-xxxx`: sorts by start time, unique enough for one project's scratch folder."""
    return time.strftime("%Y%m%d-%H%M-") + "".join(secrets.choice(_ALPHABET) for _ in range(4))


def last_written(folder: Path) -> float:
    """The newest mtime of anything in `folder` (itself included)."""
    newest = folder.stat().st_mtime
    for root, dirs, files in os.walk(folder):
        for name in dirs + files:
            try:
                newest = max(newest, os.lstat(os.path.join(root, name)).st_mtime)   # a link: its own time
            except OSError:
                continue
    return newest


def kept_until(written: float) -> str:
    """The day a session folder last written at `written` is swept from (local date)."""
    return datetime.fromtimestamp(written + KEEP_DAYS * 86400).strftime("%Y-%m-%d")


def sweep_old_sessions(scratch_root: Path, keep: str, now: float | None = None) -> list[str]:
    """Delete the session folders under `scratch_root` that nothing wrote to for `KEEP_DAYS`, except
    `keep` (this session). Logs each to `<scratch_root>/_swept.jsonl`; returns their names. Never raises:
    a folder that cannot be removed stays for the next sweep."""
    now = time.time() if now is None else now
    swept = []
    try:
        folders = [p for p in Path(scratch_root).iterdir() if p.is_dir() and p.name != keep]
    except OSError:
        return swept
    for folder in sorted(folders):
        try:
            written = last_written(folder)
            if now - written < KEEP_DAYS * 86400:
                continue
            shutil.rmtree(folder)
        except OSError:
            continue
        swept.append(folder.name)
        try:
            with open(Path(scratch_root) / SWEPT_LOG, "a", encoding="utf-8") as f:
                f.write(json.dumps({"at": datetime.fromtimestamp(now).isoformat(timespec="seconds"),
                                    "session": folder.name, "lastWritten":
                                    datetime.fromtimestamp(written).isoformat(timespec="seconds"),
                                    "by": keep}) + "\n")
        except OSError:
            pass
    return swept


class ScratchError(RuntimeError):
    """A refusal or a kernel that could not start — the message is for the agent."""


class _Worker:
    """One kernel process for one project."""

    def __init__(self, project_uid: str, project_dir: Path, scratch: Path, python: str):
        self.project_uid, self.project_dir, self.scratch = project_uid, project_dir, scratch
        scratch.mkdir(parents=True, exist_ok=True)
        env = dict(os.environ, MPLBACKEND="Agg", PYTHONIOENCODING="utf-8", PYTHONUNBUFFERED="1")
        self._log = open(scratch / KERNEL_LOG, "ab")
        self.proc = popen_tree([python, "-m", "cecelia.scratch.kernel", "--project-uid", project_uid,
                                "--project-dir", str(project_dir), "--scratch", str(scratch)],
                               stdin=subprocess.PIPE, stdout=subprocess.PIPE, stderr=self._log,
                               cwd=str(scratch), env=env)
        self.lines: queue.Queue = queue.Queue()
        threading.Thread(target=self._read, name="scratch-kernel-out", daemon=True).start()
        self.n = 0
        ready = self._next(START_TIMEOUT_S)
        if ready is None or not ready.get("ready"):
            why = (ready or {}).get("error") or f"no answer within {START_TIMEOUT_S:.0f}s"
            self.stop()
            raise ScratchError(f"the scratch kernel did not start: {why} (log: {scratch / KERNEL_LOG})")
        self.preset = ready.get("preset", [])

    def _read(self) -> None:
        try:
            for line in self.proc.stdout:
                try:
                    self.lines.put(json.loads(line.decode("utf-8")))
                except ValueError:
                    continue
        except (OSError, ValueError):   # closed by stop()
            pass
        self.lines.put(None)   # EOF: the kernel is gone

    def _next(self, timeout: float):
        try:
            return self.lines.get(timeout=timeout)
        except queue.Empty:
            return None

    def alive(self) -> bool:
        return self.proc.poll() is None

    def request(self, op: str, timeout_s: float, **kw) -> dict:
        self.n += 1
        msg = json.dumps({"id": self.n, "op": op, **kw}) + "\n"
        self.proc.stdin.write(msg.encode("utf-8"))
        self.proc.stdin.flush()
        reply = self._next(timeout_s)
        if reply is not None:
            return reply
        if not self.alive():
            raise ScratchError("the scratch kernel exited during the call; its state is gone "
                               f"(log: {self.scratch / KERNEL_LOG})")
        # The timeout: interrupt out of band, never a message queued behind the running code.
        if interrupt(self.proc):
            reply = self._next(INTERRUPT_GRACE_S)
            if reply is not None:
                reply["timeout"] = (f"stopped after {timeout_s:.0f}s (timeout_s); the namespace is kept but "
                                    "may be partial — anything the stopped code was assigning may be missing")
                return reply
        self.stop()
        return {"ok": False, "killed": True,
                "error": f"timed out after {timeout_s:.0f}s and the kernel did not stop: it was killed, and "
                         "its state is gone. The next call starts a fresh kernel."}

    def stop(self) -> None:
        if self.alive():
            kill_tree(self.proc, term_grace=2.0)
        for f in (self.proc.stdin, self.proc.stdout, self._log):
            try:
                f.close()
            except (OSError, ValueError):
                pass
        self.proc.wait(timeout=10)


class ScratchSupervisor:
    """This MCP server's scratch kernel: started on the first call, one call at a time."""

    def __init__(self, project_dir_for, session: str | None = None, python: str = sys.executable):
        # project_dir_for(project_uid) -> the project's folder; this session's folder is its scratch/<session>
        self._project_dir_for = project_dir_for
        self.session = session or new_session_id()
        self.python = python
        self._worker: _Worker | None = None
        self._lock = threading.Lock()
        self._since: float | None = None

    def scratch_dir(self, project_dir: Path) -> Path:
        return Path(project_dir) / "scratch" / self.session

    def run(self, project_uid: str, code: str, reset: bool = False, timeout_s: int = 300) -> dict:
        if not self._lock.acquire(blocking=False):
            since = self._since or time.time()
            raise ScratchError(f"busy: another run_scratch call is running since "
                               f"{datetime.fromtimestamp(since).strftime('%H:%M:%S')} "
                               f"({time.time() - since:.0f}s); wait for it, then call again")
        self._since = time.time()
        try:
            return self._run(project_uid, code, reset, max(1, int(timeout_s)))
        finally:
            self._since = None
            self._lock.release()

    def _run(self, project_uid: str, code: str, reset: bool, timeout_s: int) -> dict:
        notes = []
        w = self._worker
        if w is not None and (w.project_uid != project_uid or not w.alive()):
            notes.append(f"a fresh kernel: the last one was for project {w.project_uid}"
                         if w.project_uid != project_uid else "a fresh kernel: the last one had exited")
            w.stop()
            self._worker = w = None
        if w is None:
            project_dir = Path(self._project_dir_for(project_uid))
            swept = sweep_old_sessions(project_dir / "scratch", keep=self.session)
            w = self._worker = _Worker(project_uid, project_dir, self.scratch_dir(project_dir), self.python)
            notes.append("kernel started; preset: " + ", ".join(w.preset))
            if swept:
                notes.append(f"removed {len(swept)} scratch folder(s) of earlier sessions unused for "
                             f"{KEEP_DAYS} days ({SWEPT_LOG})")
        elif reset:   # a kernel that just started is clean already
            rr = w.request("reset", 120)
            notes.append("namespace reset" if rr.get("ok") else str(rr.get("error")))
        t0 = time.time()
        since = t0 - _MTIME_SLACK
        reply = w.request("run", timeout_s, code=code) if code.strip() else {"ok": True}
        if reply.get("killed"):
            self._worker = None
        # The walk is ours, not the kernel's: a call that ended in a kill is walked too.
        reply["changed_in_project"], reply["changed_in_project_total"], walk_ms = changed_since(w.project_dir, since)
        reply["walk_ms"] = round(walk_ms, 1)
        out = self._shape(reply, w, notes)
        self._log_call(w.scratch, t0, reply, reset, code)
        return out

    @staticmethod
    def _shape(r: dict, w: _Worker, notes: list) -> dict:
        out = {"ok": bool(r.get("ok")), "scratch": str(w.scratch)}
        for k in ("output", "value", "error", "timeout"):
            if r.get(k):
                out[k] = r[k]
        made = [str(w.scratch / p) for p in r.get("scratch_created", [])]
        changed = [str(w.scratch / p) for p in r.get("scratch_modified", [])]
        if out["ok"] and (r.get("output") or r.get("value") or made or changed):
            out["kept"] = NOT_KEPT
        if made:
            out["scratch_files_created"] = made
            out["scratch_kept_until"] = (f"{kept_until(time.time())}: scratch is deleted {KEEP_DAYS} days after "
                                         "its last write")
        if changed:
            out["scratch_files_modified"] = changed
        if any(p.lower().endswith(SHOWABLE_EXT) for p in made + changed):
            out["show_it"] = SHOW_HINT
        if r.get("labels_unshown"):
            out["labels_not_shown"] = LABELS_HINT
        if r.get("outside_writes"):
            out["wrote_outside_scratch"] = r["outside_writes"]
        if r.get("changed_in_project"):
            out["changed_during_this_call_by_anyone"] = {
                "paths": r["changed_in_project"], "total": r.get("changed_in_project_total"),
                "note": "files in the project (outside scratch/, not inside .zarr stores) whose mtime moved "
                        "during this call — by this code, the user's GUI, a running task or a notebook. "
                        "wrote_outside_scratch lists this code's own Python-level writes; a C library "
                        "(h5py) or a subprocess writing is seen only here; " + WALK_BLIND_SPOT + "."}
        if "walk_ms" in r:
            out["walk_ms"] = r["walk_ms"]
        if "duration_ms" in r:
            out["duration_ms"] = r["duration_ms"]
        if notes:
            out["notes"] = notes
        return out

    def _log_call(self, scratch: Path, t0: float, r: dict, reset: bool, code: str) -> None:
        row = {"at": datetime.fromtimestamp(t0).isoformat(timespec="seconds"),
               "session": self.session, "wall_ms": round((time.time() - t0) * 1000),
               "kernel_ms": r.get("duration_ms"), "ok": bool(r.get("ok")),
               "error": ((r.get("error") or "").strip().splitlines() or [None])[-1],
               "interrupted": bool(r.get("interrupted")), "killed": bool(r.get("killed")),
               "reset": reset, "code_chars": len(code), "code": code, "output_chars": r.get("output_chars", 0),
               "value_chars": len(r.get("value") or ""), "walk_ms": r.get("walk_ms")}
        try:
            with open(scratch / CALLS_LOG, "a", encoding="utf-8") as f:
                f.write(json.dumps(row) + "\n")
        except OSError:
            pass

    def stop(self) -> None:
        if self._worker is not None:
            self._worker.stop()
            self._worker = None
