"""Run a command and, on a timeout, kill everything it started — not only the command.

`subprocess.run(timeout=)` kills the command alone: the workers and test runners it forked live on,
holding the output pipe (on Windows `run` then waits on it) and the CPU. The Python twin of Julia's
`_kill_tree` (`app/src/jobs.jl`); used by the recital's mutation step (`test_value`,
`scripts/mutate_changed.py`) and on-base test runs, its `claude -p` reviewers (`recital._default_runner`),
the judge's streamed fix sessions and its other commands, the recital among them (`scripts/judge/auto_fix.py`),
the weekly judge's coherence tools (`scripts/judge/coherence.py`) and the
agent-eval runners' SIGTERM teardown (`exit_on_sigterm`).
"""
from __future__ import annotations

import os
import signal
import subprocess
import sys
import time
import typing as _t


def kill_tree(p: subprocess.Popen, term_grace: float) -> None:
    """Kill `p` and everything it started (`popen_tree` put them in one session). POSIX: SIGTERM to
    the group, then SIGKILL once it is empty or `term_grace` is up; the SIGTERM lets a `run_tree`
    caller inside (`exit_on_sigterm`) kill its own session's children first.
    Windows: `taskkill /T`, which walks the tree by parent pid, nested groups included."""
    if os.name == "posix":
        def group(sig: int) -> bool:
            try:
                os.killpg(p.pid, sig)
                return True
            except (ProcessLookupError, PermissionError):
                return False
        if term_grace > 0 and group(signal.SIGTERM):
            end = time.monotonic() + term_grace
            while time.monotonic() < end:
                p.poll()   # reap the leader, else it stays in the group as a zombie
                if not group(0):
                    return
                time.sleep(0.05)
        group(signal.SIGKILL)
    else:
        subprocess.run(["taskkill", "/F", "/T", "/PID", str(p.pid)], capture_output=True, timeout=30)
    p.kill()


def interrupt(p: subprocess.Popen) -> bool:
    """Ctrl-C for `p` alone (SIGINT: a KeyboardInterrupt in a Python child), so it can stop what it is
    doing and live on. POSIX only — returns False on Windows, where a child in its own process group
    gets no Ctrl-C; the caller then falls back to `kill_tree`. Used by run_scratch's timeout
    (`cecelia_mcp/scratch.py`)."""
    if os.name != "posix" or p.poll() is not None:
        return False
    try:
        os.kill(p.pid, signal.SIGINT)
        return True
    except (ProcessLookupError, PermissionError):
        return False


def popen_tree(cmd: _t.Sequence[str], **kw) -> subprocess.Popen:
    """`subprocess.Popen(cmd, **kw)` in a session (Windows: a process group) of its own, so
    `kill_tree` reaches everything it starts. For a caller that reads the output as it comes
    (`run_tree` waits for it all); pair it with `kill_tree` on a timeout, never `p.kill()`."""
    if os.name == "posix":
        kw["start_new_session"] = True
    else:
        kw["creationflags"] = kw.get("creationflags", 0) | subprocess.CREATE_NEW_PROCESS_GROUP
    return subprocess.Popen(cmd, **kw)


def run_tree(cmd: _t.Sequence[str], *, timeout: float | None, term_grace: float = 5.0,
             input: _t.AnyStr | None = None, **kw) -> subprocess.CompletedProcess:
    """`subprocess.run(cmd, capture_output=True, timeout=…, input=…)`, but a timeout (or an exception,
    a Ctrl-C, a SIGTERM turned into one) kills the command's whole process tree. `subprocess.run`
    kills the command only: mutmut's workers and the test runners they fork live on, holding the
    output pipe (Windows then waits on it) and the CPU. Raises `subprocess.TimeoutExpired`."""
    # its own session has no terminal to read
    kw.setdefault("stdin", subprocess.DEVNULL if input is None else subprocess.PIPE)
    with popen_tree(cmd, stdout=subprocess.PIPE, stderr=subprocess.PIPE, **kw) as p:
        try:
            out, err = p.communicate(input, timeout=timeout)
        except BaseException as e:
            kill_tree(p, term_grace)
            try:
                out, err = p.communicate(timeout=5)
            except subprocess.TimeoutExpired:   # a process that left the tree holds the pipe: give up on it
                out = err = None
            if isinstance(e, subprocess.TimeoutExpired):
                raise subprocess.TimeoutExpired(cmd, timeout, out, err) from None
            raise
    return subprocess.CompletedProcess(cmd, p.returncode, out, err)


def exit_on_sigterm() -> None:
    """Turn SIGTERM into `SystemExit`, so a `run_tree` blocked in this process kills its children
    (in a session of their own, out of reach of the SIGTERM the caller's `kill_tree` sends here)."""
    signal.signal(signal.SIGTERM, lambda *_: sys.exit(128 + signal.SIGTERM))
