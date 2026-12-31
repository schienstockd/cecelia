"""The scratch kernel: a Python process with state, one per agent session (docs/todo/AGENT_SCRATCH_PLAN.md).

    python -m cecelia.scratch.kernel --project-uid <uid> --project-dir <dir> --scratch <dir>

Protocol — one JSON object per line, utf-8, both ways:

- stdout, first line: ``{"ready": true, "preset": [...]}`` or ``{"ready": false, "error": "..."}``.
- stdin: ``{"id": n, "op": "run", "code": "..."}`` | ``{"id": n, "op": "reset"}``.
- stdout: one reply per request (`_run` lists its keys).

The protocol owns the process's REAL stdout: at start it is moved to a private fd, and fds 1 and 2 are
pointed at a per-call capture file, so neither `print` nor a C library writing to fd 1 can corrupt it.

SIGINT (sent by the supervisor on a timeout) raises KeyboardInterrupt only while user code runs. EOF on
stdin — the supervisor is gone, however it went — ends the process at once, even mid-call.
"""
from __future__ import annotations

import argparse
import ast
import io
import json
import linecache
import os
import queue
import signal
import sys
import tempfile
import threading
import time
import traceback

from cecelia.scratch import tripwire
from cecelia.scratch.label_watch import LabelWatch

OUTPUT_CAP = 20_000   # chars of stdout+stderr returned per call
VALUE_CAP = 10_000    # chars of the last value's text


def cap(text: str, limit: int, what: str) -> str:
    """`text` cut to `limit` chars (head and tail kept) with a note saying how much was dropped."""
    if len(text) <= limit:
        return text
    head, tail = text[: limit * 3 // 4], text[-(limit // 4):]
    return f"{head}\n… [{what} truncated: {len(text) - len(head) - len(tail)} of {len(text)} chars dropped; " \
           f"write large output to a file in SCRATCH] …\n{tail}"


def value_text(v) -> str:
    """The text a value is shown as: a DataFrame / Series as shape + head, an array as a short repr."""
    mod = type(v).__module__ or ""
    if mod.startswith("pandas"):
        import pandas as pd
        if isinstance(v, (pd.DataFrame, pd.Series)):
            with pd.option_context("display.max_columns", 30, "display.width", 200,
                                   "display.max_colwidth", 60):
                kind = "DataFrame" if isinstance(v, pd.DataFrame) else "Series"
                return f"{kind} shape={v.shape}\n{v.head(10).to_string()}"
    if mod == "numpy":
        import numpy as np
        if isinstance(v, np.ndarray):
            with np.printoptions(threshold=200, edgeitems=3):
                return f"ndarray shape={v.shape} dtype={v.dtype}\n{v!r}"
    return repr(v)


class Kernel:
    def __init__(self, scratch: str, project_dir: str, namespace_factory):
        self.scratch = os.path.abspath(scratch)
        self._factory = namespace_factory
        self.ns = self._fresh()
        self.hook = tripwire.WriteHook(self.scratch, project=project_dir)
        self.labels = LabelWatch()
        self.n = 0
        self.running = False

    def _fresh(self) -> dict:
        ns = {"__name__": "__main__", "__builtins__": __builtins__}
        ns.update(self._factory())
        return ns

    def reset(self) -> dict:
        self.ns = self._fresh()
        return {"ok": True, "reset": True}

    def _exec(self, code: str):
        """Run `code` in the namespace; a trailing expression is evaluated and returned (like IPython)."""
        self.n += 1
        fname = f"<scratch-{self.n}>"
        linecache.cache[fname] = (len(code), None, code.splitlines(True), fname)   # tracebacks show lines
        tree = ast.parse(code, fname)
        last = None
        if tree.body and isinstance(tree.body[-1], ast.Expr):
            last = ast.Expression(tree.body.pop().value)
        exec(compile(tree, fname, "exec"), self.ns)
        if last is not None:
            v = eval(compile(last, fname, "eval"), self.ns)
            if v is not None:
                self.ns["_"] = v
            return v
        return None

    def run(self, code: str) -> dict:
        """One call; its output goes wherever fds 1/2 point (`main` captures them per call)."""
        before = tripwire.snapshot(self.scratch)
        self.labels.before(self.ns)
        t0 = time.perf_counter()
        reply = {"ok": True, "value": None, "error": None, "interrupted": False}
        self.hook.start()
        self.running = True
        try:
            v = self._exec(code)
            if v is not None:
                reply["value"] = cap(value_text(v), VALUE_CAP, "value")
        except KeyboardInterrupt:
            reply.update(ok=False, interrupted=True, error="KeyboardInterrupt: stopped by the timeout")
        except BaseException as e:   # SystemExit too: user code never ends the kernel
            tb = e.__traceback__   # from the call's own code on: the kernel's frames say nothing
            while tb is not None and not tb.tb_frame.f_code.co_filename.startswith("<scratch-"):
                tb = tb.tb_next
            reply.update(ok=False, error="".join(traceback.format_exception(type(e), e, tb)))
        finally:
            self.running = False
            outside = self.hook.stop()
            try:
                sys.stdout.flush()
            except Exception:  # noqa: BLE001
                pass
        reply["duration_ms"] = round((time.perf_counter() - t0) * 1000)
        created, modified = tripwire.diff_snapshots(before, tripwire.snapshot(self.scratch))
        reply["scratch_created"], reply["scratch_modified"] = created, modified
        reply["labels_unshown"] = reply["ok"] and self.labels.unshown(self.ns, code, created + modified)
        reply["outside_writes"] = outside   # the project walk is the supervisor's (cecelia_mcp/scratch.py)
        return reply


def _reader(q: "queue.Queue") -> None:
    """stdin → queue; EOF (the supervisor is gone) ends the process at once, even mid-call."""
    stdin = io.TextIOWrapper(sys.stdin.buffer, encoding="utf-8")
    for line in stdin:
        if line.strip():
            q.put(line)
    os._exit(0)


def main(argv=None) -> None:
    ap = argparse.ArgumentParser()
    ap.add_argument("--project-uid", required=True)
    ap.add_argument("--project-dir", required=True)
    ap.add_argument("--scratch", required=True)
    a = ap.parse_args(argv)

    # The protocol channel is the real stdout, moved to a private fd before anything can print.
    proto = io.TextIOWrapper(os.fdopen(os.dup(1), "wb"), encoding="utf-8")
    os.dup2(2, 1)   # between calls a stray write to fd 1 goes to the log (stderr), never the protocol
    os.makedirs(a.scratch, exist_ok=True)
    os.chdir(a.scratch)

    def send(obj) -> None:
        proto.write(json.dumps(obj, default=str) + "\n")
        proto.flush()

    def factory():
        from cecelia.cecelia_client import scratch_env
        return scratch_env(a.project_uid, a.scratch)

    os.environ.setdefault("MPLBACKEND", "Agg")
    try:
        kernel = Kernel(a.scratch, a.project_dir, factory)
    except Exception as e:  # noqa: BLE001 — the supervisor reports why the kernel could not start
        send({"ready": False, "error": f"{type(e).__name__}: {e}"})
        return
    send({"ready": True, "preset": sorted(k for k in kernel.ns if not k.startswith("__"))})

    def on_sigint(signum, frame):
        if kernel.running:
            raise KeyboardInterrupt
    signal.signal(signal.SIGINT, on_sigint)

    q: queue.Queue = queue.Queue()
    threading.Thread(target=_reader, args=(q,), name="stdin", daemon=True).start()
    saved1, saved2 = os.dup(1), os.dup(2)
    while True:
        req = json.loads(q.get())
        if req.get("op") == "reset":
            try:
                send({"id": req.get("id"), **kernel.reset()})
            except Exception as e:  # noqa: BLE001 — the presets need the API; say so, keep the kernel
                send({"id": req.get("id"), "ok": False, "error": f"reset failed: {type(e).__name__}: {e}"})
            continue
        with tempfile.TemporaryFile() as cap_file:
            sys.stdout.flush()
            sys.stderr.flush()
            os.dup2(cap_file.fileno(), 1)
            os.dup2(cap_file.fileno(), 2)
            sys.stdout = sys.stderr = io.TextIOWrapper(os.fdopen(os.dup(1), "wb"), encoding="utf-8",
                                                       errors="replace", line_buffering=True)
            try:
                reply = kernel.run(req.get("code", ""))
            finally:
                try:
                    sys.stdout.close()
                except Exception:  # noqa: BLE001
                    pass
                os.dup2(saved1, 1)
                os.dup2(saved2, 2)
                sys.stdout, sys.stderr = sys.__stdout__, sys.__stderr__
            cap_file.seek(0)
            text = cap_file.read().decode("utf-8", errors="replace")
        reply["output"] = cap(text, OUTPUT_CAP, "output")
        reply["output_chars"] = len(text)
        send({"id": req.get("id"), **reply})


if __name__ == "__main__":
    main()
