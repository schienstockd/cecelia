# Agent scratch space: plan

**Status:** planning (2026-12-06) · branch `docs/agent-scratch-plan` (worktree `agent-scratch`). No brief:
from a conversation about what makes Cecelia comfortable for an agent; evidence below is a transcript count.

## Goal

An agent working in a Cecelia project can run code against the project's data straight away, see what
it gets, and turn what it keeps into a notebook, a kept analysis or a module in one step. What counts as a result does not change:
plots, boards, claims and the methods report still read only registered steps, notebooks and modules
(a kept analysis is a module).

## Evidence (2026-12-06)

The 9 analysis sessions that used Cecelia's MCP tools between 15 and 25 Nov 2026: 6 started in the home
directory (`8ed01e6a`, `9296c894`, `957bd6c6`, `a3d52e3f`, `d817a2bb`, `debe4fff`) and 3 from the gap
pilot (`8668f80e`, `97a97df0`, `496072bc`). Dev and eval sessions were left out (the agent is building
Cecelia there, not using it). One user, small sample, all before the 3 Dec module rule.

| Pattern | Sessions | What happened |
|---|---|---|
| Left Cecelia to compute | 1 (`d817a2bb`, AF run vs old run) | ~15 Bash calls; ~8 spent finding the project folder (`find /` timed out at 120 s) and a Python with `anndata` (landed on the legacy R-Cecelia conda env). Read `cells.h5ad` directly, so populations were rebuilt by hand from cluster ids. Results (cross-tables, marker AUCs, biaxial plots) stayed in `/tmp` |
| Bash only to parse an oversized tool output | 2 (`957bd6c6`, `debe4fff`; `d817a2bb` too) | `get_image_info` / `get_cluster_summary` output was saved to a file; the agent parsed it with Python |
| Hit a rule or missing tool and stopped | 4 | one cluster per population (409); track clusters → populations (422 from `add_filter_pop`); no fold/blur check; a taken population name (409, renamed) |
| Repeated a failing call | 1 (`97a97df0`) | `add_boolean_pop` on images with nothing to exclude: `pops: []` and no `not_pops`, 422 twelve times, then `pops: ["/qc"]`. A `not_pops`-only call worked. The message has since been reworded (#2570, 2026-11-27); nothing left to fix |
| First calls refused by the harness | all 6 home-dir sessions | "a hook changed this call's input after auto mode reviewed it" on the first 2–4 Cecelia calls |

**Fixed since:** the agent can now edit a cluster grouping (`set_cluster_pops`, #2297, 2026-11-17), and
track clusters become populations through `add_cluster_pops` with a `trackclust` run (#2294;
`mcp/cecelia_mcp/server.py` `get_populations` docstring, popType list). Neither is in this plan.

Method and scripts: transcripts in `~/.claude/projects/-home-dominik/` and
`~/.claude/projects/-tmp-claude-1000--home-dominik-cc-workspace-cecelia-d15550c3-*-scratchpad-gap-pilot/`;
sessions chosen by their Cecelia MCP calls and the absence of repo edits.

## What exists

- **The REPL contract** — `docs/REPL.md`, served by `get_repl_api`: `load_project` / `image_by_uid`,
  `pop_df` (gates evaluated in-process), `label_props |> as_df`, `track_props`. Populations are evaluated
  in Julia. Python's `PopUtils.pop_df` (`python/cecelia/utils/pop_utils.py`) asks the Julia API for
  membership (`CeceliaClient.cells_in_pops`) and covers `flow` pops only.
- **Notebooks** — `create_notebook` / `revise_notebook` (`mcp/cecelia_mcp/server.py`): the agent writes
  Pluto cells, **the user runs them**. The agent never sees output. Pluto server, env and sysimage:
  `api/src/notebooks_api.jl`, `docs/NOTEBOOKS.md`.
- **Debug REPL** — `POST /api/repl` (`api/src/repl_api.jl`): evaluates in the server process, off unless
  `CECELIA_REPL=1` and loopback-bound. Not offered to agents.
- **Resident worker pattern** — `preview/preview_worker.py` + `api/src/preview_api.jl`: a long-lived
  process started on demand, stopped with the app (`_stop_preview_worker!`).
- **Starting runs** — the `cecelia-autonomous` server (`run_task`, `run_chain`). In GUI mode (the plugin sets
  `CECELIA_MCP_GUI=1`) each call is approved by the user, with the refusals in
  `docs/todo/AGENT_GUI_RUNS_PLAN.md`. The agent-eval runner also starts it, with no built-in tools and
  permissions skipped (`scripts/agent_eval/run_app.py`); creation tools are gated per mode
  (`_no_gui_tool`, `mcp/cecelia_mcp/autonomous_server.py`).
- **Dropped-in modules** record their code (#2723): a sha256 over the `.jl`, spec and folder `.py`, a
  copy at `<project>/moduleCode/<sha256>/` that goes with an export, `code` on the lineage step, and
  "custom code … (sha256 …)" in the methods report. Modules can be `"scope": "set"`
  (`docs/CUSTOM_MODULES.md`).
- **GUI mode refuses a run whose writes it cannot name.** `write_refusals` (`mcp/cecelia_mcp/gui_mode.py`)
  needs a named output (`run_write_check`, `app/src/tasks/chain/preflight.jl`) or declared new columns;
  a module that only writes files (a table, a plot) is refused as "declares no output".

## Decisions (proposed 2026-12-06; Python added the same day)

1. **Two languages, Python first.** `run_scratch(project_uid, code, language = "python" | "julia")`.
   - **Python** is what the one agent that left Cecelia reached for (`d817a2bb`), what agents write most
     reliably, and where image-level work lives (scikit-image, scanpy, sklearn are in the pixi env). It
     reads through the existing readers, never a raw `.h5ad`: `LabelPropsView`
     (`python/cecelia/utils/label_props_utils.py`) for columns, `PopUtils.pop_df`
     (`python/cecelia/utils/pop_utils.py`) for populations, and the readers in `zarr_utils` for images.
     Membership comes from the Julia API (`/api/gating/membership`, `api/src/gating_api.jl`), so
     there is no second gating engine. `CeceliaClient` is bound to one image
     (`python/cecelia/cecelia_client.py`), so the worker is preset with a project view instead: set →
     image uids, and per image its task dir, channel names and a `CeceliaClient`. It lives in
     `python/cecelia/cecelia_client.py` (which already finds the port and token), not a third client,
     and reads from the Julia API, never from `ccid.json`. `/api/images` returns uid, name, set and
     attributes today (`api/src/routes/image.jl`); channel names are already shaped by `_image_payload`
     (`api/src/routes/helpers.jl`, served by `/api/images/meta`), so the view reads that and only the
     task dir is added there, behind an opt-in flag that `list_images` doesn't send, so the tool's reply
     does not grow and image metadata keeps one shape. Without it a Python session spends its calls finding paths, which is the
     friction this plan exists to remove.
   - **Julia** uses the REPL contract (`load_project` / `pop_df` / `label_props`). It stays for table
     analysis the user wants as a notebook, since Pluto notebooks are Julia.
2. **Resident workers, not the debug REPL.** One process per language, each started on its first call,
   stopped after an idle timeout and with the app, like the preview worker. Python runs in the pixi
   default env and is spawned the way the preview worker is (`app/src/preview.jl`: `python_bin_for`,
   `PYTHONPATH => _python_dir()`), so `import cecelia.*` works with no path set-up. `run_py` is not the
   launcher here: it runs a one-shot script per task, while this worker stays resident. `app/src/preview.jl`
   says a resident Python process over WS has one implementation here, so `PreviewWorker` (launch, ping,
   kill-the-tree close) is generalised, not cloned: the env is already a field, so what moves out is
   the preview-specific port and env vars (`preview.jl`, `CECELIA_PREVIEW_PORT`, BLAS caps), and the
   scratch worker gets its own entry in `SERVICE_PORT_BASE` / `SERVICE_PORT_ENV` (`app/src/ports.jl`). Julia: first check whether a session on the Pluto server
   (`api/src/notebooks_api.jl`; lazy-launched, so a first call waits for it) can serve as the kernel.
   It can only if code can be evaluated straight into a notebook's workspace outside reactivity: one
   call per cell can't work, since a kernel reassigns names and Pluto refuses a name defined twice; only if it can't does Julia get its own process,
   on the Pluto env, using the sysimage when
   `pluto/sysimage_stamp.jl` says it is current. Both are spawned with `spawn_logged(…; lifeline =
   true)` (`app/src/lifeline.jl`, as the preview worker and Pluto are). A crash or a runaway loop costs
   the worker, never the server. State persists between calls (a kernel), and `reset=true` starts clean.
   - **One worker per session and language**, keyed by the autonomous MCP server process: Claude Code
     spawns one stdio server per session, so no caller stamp is needed (the stamp is what F1 changes,
     and it fails open). Two Claude sessions on one project never share a namespace, and
     `scratch/<session>/` uses the same key. The idle timeout bounds how many run.
   - **One call at a time.** A call made while another runs in that worker is refused with "busy,
     running since …". Each call has a timeout (default 5 min, `timeout_s` to raise it); when it fires
     the worker is interrupted out of band (SIGINT, not a message queued behind the running code) and the
     reply says the call was stopped and kernel state may be partial. Nothing sends SIGINT to a child
     today, and Windows can't, so the interrupt is a new helper beside `_kill_tree` (under the
     process-kill ratchet); on Windows, and when a worker ignores the interrupt, the worker is killed and
     restarted clean and the reply says its state is gone.
   - **One setup function** (`scratch_env()`, in `python/cecelia/`) builds the project view, `SCRATCH`
     and the client. The worker calls it at start, and the promoted `_run.py` template calls it with
     the run's output folder as `SCRATCH`, so scratch and the kept code can't drift. Julia gets the
     same in its preamble. (From biopb's `workflow_env()`, via cecelia-f5's comparison.)
3. **On the `cecelia-autonomous` server, registered only in GUI mode and in no-GUI chat mode.** Those are
   the sessions where a user approves each call (or allows it for the session) and the agent has its
   own file tools. It is not offered in the agent-eval runner, which has no unapproved code path today;
   this tool would be the first. The reply carries stdout and the last value's text (both capped), a
   DataFrame's shape and head, and the paths of files the call wrote under scratch. A figure saved as
   PNG is read with the file tools.
4. **Scratch lives in the project**, at `<project>/scratch/<session>/`. It is the worker's working
   directory and is given to the code as a `SCRATCH` constant, so results outlive the session instead
   of dying in `/tmp`. **Export skips the top-level `scratch/` only**, by a name check at the project
   root in `app/src/project_io.jl`. A `_SKIP_DIR_SUFFIXES` entry won't do: it matches any folder ending
   in `scratch` at any depth. A bundle carries results, not exploration.
5. **Scratch is exploration.** Nothing in Cecelia reads `scratch/`: not plots, boards, the claim check
   or the methods report. The guidance (`mcp/cecelia_mcp/guidance.py`) gains one line: a number you
   report comes from a registered step, a tool, a notebook or a module; scratch is for finding it.
6. **A tripwire, not a fence.** In Python a `sys.addaudithook` in the worker sees each `open` for
   writing, and `os` rename/remove, as the code does it, so the reply names the worker's own writes
   outside `scratch/` with no confusion with other writers. The hook sees only Python-level calls: a C
   library opening a file itself (h5py, so `write_h5ad`) or a subprocess is invisible to it, so the
   mtime walk below runs for Python too as the backstop, and the reply says which writes the hook
   cannot see. It reports, it doesn't
   refuse; its ignore list covers dask spill, caches, matplotlib config and temp. (biopb designs the
   same hook as a refusal, not yet built.) For both languages, after each call the worker lists
   files outside `scratch/` whose mtime moved during the call, and the reply names them as "changed during this call", without saying who
   changed them: the user's GUI, running tasks and notebooks write to the project at the same time. A path
   under an image with a task running in that window is kept and marked with that task (`<fn>` on
   `<image>`), so scratch code writing beside a running task shows up as a collision. The agent checks
   before calling anything a bug. It walks the project itself
   (`walkdir` with an mtime check, skipping the inside of `*.zarr`). `_dir_bytes` can't be reused: it
   shells out to `du` on Unix and never reads mtimes. The sessions this tool is offered in (Decision 3)
   have Bash anyway, so the tripwire catches accidents and doesn't stop intent. P1 times the walk on
   the largest local project; over a second, it is dropped and only the Python hook remains, with the
   gap stated in the reply.
7. **Promotion by a clean rerun.** The agent writes the code it wants to keep:
   not the raw call history, because a kernel reassigns names across calls.
   - **Julia → notebook.** `promote_scratch(…, to = "notebook", cells)` first writes the cells to a temp
     file in `scratch/` and runs it **headlessly in Pluto** (`SessionActions.open(…; run_async =
     false)`, the path the `NOTEBOOK_PLAYGROUND_PLAN.md` spike ran). Pluto's own rules decide: a name
     defined in two cells, or a failing cell, comes back to the agent as an error. The temp file is serialised by
     `_pluto_notebook_source`, the function the real write uses (it prepends the env-activation cell),
     so the pre-run tests the notebook the user will open. Only cells Pluto accepts go through
     `create_notebook`, whose route (`/api/notebooks/write`, `api_notebooks_write` in
     `api/src/notebooks_api.jl`) registers the notebook as it writes it. A refused attempt therefore leaves no entry,
     and a retry under the same name is not blocked by a 409.
   - **Python → kept analysis** (`to = "analysis"`), for a result to read: tables and plots, like the
     `d817a2bb` comparison. It is a module in the `analysis` category, `"scope": "set"`, so the same
     Python is kept, not rewritten in Julia, and #2723 records it. Its outputs go to
     `<project>/analyses/<name>/<run>/`, which an export carries (unlike `scratch/`). Two pieces are new:
     - **An `analysis` output kind** in `run_write_check`. The module's name is fixed, so `run` is the
       one param the check renames for a `free` name. Existence is read from the project folder
       (`analyses/<name>/<run>/`), not from any image: `run_replaces` and the per-image `replaces` map
       (`app/src/run_provenance.jl`, `app/src/tasks/chain/preflight.jl`) can't see a project-level
       output, so this kind gets its own branch that reports `replaces` keyed by the project, and the
       `write_refusals` message names the run folder instead of "N image(s)". A new run is then allowed:
       it adds files beside the user's work and changes nothing they read.
     - **A listing.** `list_notebooks` gains kept analyses (name, runs, output files), so the agent
       finds them where notebooks are. For the user, the first kept analysis adds the generic
       `/custom/analysis` page and a "Custom" sidebar group (`docs/CUSTOM_MODULES.md`, categories). We
       accept that page: it is where a kept analysis is rerun by hand. A retry keeps its name (below), so
       failed attempts don't pile up there.
     - **In chains.** A kept analysis is a set-scope module, so it can be a chain node with no new
       machinery (`app/src/tasks/chain/api.jl` runs set-scope nodes once after all images), and new
       images get the same recorded code. Set-scope nodes are never reused (`chain/reuse.jl`), so each
       chain run runs it again; inside a chain `run` defaults to the chain run's id, so a later chain run
       never writes over an earlier one (a chain the user starts doesn't pass the GUI-mode check).
       `suggest_chain` never adds one by itself: the agent or the user adds it as a visible step.
   - **Python → module** (`to = "module"`), for a step that writes into the project (columns, labels).
   Both Python targets share the scaffolding: `promote_scratch(…, name, code, params, output)` writes the
     `.json` + `.jl` + `_run.py` triple from `docs/CUSTOM_MODULES.md`, and `_run.py` starts by
     calling `scratch_env()` with the run's output folder (Decision 2), so the code runs unchanged.
     - **The `.jl` is a fixed template.** It reads params and calls `run_py` on the `_run.py`, so it
       never carries the agent's code or its params. A retry under the same name rewrites the `.json`
       (picked up live: the definitions endpoint rescans it on every request) and the `_run.py` (read
       fresh by `run_py` on every run) in place, and leaves the loaded `.jl` alone. A loaded `.jl` can't
       be re-included without a server restart (`docs/CUSTOM_MODULES.md`, reloading), so promotion
       refuses a name only when the `.jl` it would write differs from the loaded one: another name
       already in use, or a template changed since. After writing a new name, promotion calls
       `POST /api/tasks/custom-modules/reload`.
     - **The spec declares the module's output**: a `namespace` / `outputValueName` param or
       `producesColumns`, the keys the write check reads (`app/src/tasks/task/spec_leaves.jl`). They are
       documented only in `docs/MODULES.md`; `docs/CUSTOM_MODULES.md` gains that section. Without that, GUI mode refuses every run as unchecked
       (`mcp/cecelia_mcp/gui_mode.py`).
     - **One run through the autonomous `run_task`, with that mode's rules**, and promotion waits for
       it (`run_task` returns on submit, `mcp/cecelia_mcp/autonomous.py`). In GUI mode, a run that
       would replace an existing output is refused and the user runs it. In no-GUI chat mode only the
       prefix and `overwrite` rules apply (`mcp/cecelia_mcp/autonomous.py`).
     - **Its code is recorded by #2723.**

   Either way the reply carries the rerun's outputs, so the agent can check them against what it found
   in scratch before it reports anything.

## Small fixes (independent of the worker)

- **F1. The caller hook trips auto mode.** `mcp/cecelia_mcp/caller_hook.py` (since #1826) stamps the
  caller's model and session by returning `updatedInput`; auto mode then refuses the call because its
  input changed after review. Fix: carry the stamp without rewriting the input. How is open (Q1).
- **F2. Oversized read outputs.** `get_image_info` gains `fields` (top-level keys to return);
  `get_cluster_summary` gains `run` (one clustering run). The default output does not change.

## Phases

- **P0**: F1–F2, each its own PR.
- **P1**: the workers, `run_scratch` (both languages), the Python project view, the scratch dir, the tripwire, the guidance line,
  and a membership test for each population type `PopUtils.pop_df` is asked for. It is wired for
  `flow` today (one segmentation per call). The route resolves the population type per pop
  (`gating_api.jl`, `api_gating_membership`), but nothing has checked that it returns cell labels for
  `clust`, `region` and `trackclust`; a type that fails is wired or refused by name, never silently
  emptied. The same holds for a pop that pools several segmentations (`live` / `clust`), which Julia's
  `pop_df` pools and `PopUtils.pop_df` does not (its docstring): the Python reader refuses it by name
  until pooling is wired, so it cannot return one segmentation's cells as the whole.
  - **Checkpoint:** rerun the `d817a2bb` ask ("compare the AF-corrected run `tissues_af` with `tissues`
    on set xxHqjQ") on mjphFQ in 3 sessions, after asking about quota.
  - **Pass:** at least 2 of the 3 sessions do the comparison through `run_scratch`, in either language,
    spend at most one call locating the data, and leave their outputs in `scratch/`.
  - **Otherwise stop after P1 and remove the tool.** That holds whether the sessions went to Bash and
    `.h5ad` instead or stopped at the read tools: either way, the worker is not what agents reach for.
- **P2**: promotion. Checkpoints:
  - one P1 comparison promoted to a notebook, where the clean rerun's numbers match scratch and the
    user gets the same numbers opening and running it in Pluto;
  - the `d817a2bb` comparison prototyped in Python and promoted to a kept analysis: one `run_task` on
    the set passes GUI mode, its tables match scratch, a second run gets a free run name instead of
    replacing the first, and the methods report names its code;
  - one Python prototype promoted to a module, whose `run_task` output matches scratch.

## Not in this plan

- A fold/blur detector: scratch is what lets the agent write one, which is the point.
- Sandboxing beyond the tripwire.
- Notebooks in Python.

## Open questions

1. F1: how to pass the caller's model and session to the MCP server without `updatedInput`.
2. Scratch retention: kept until the user deletes it, or swept after N days?
3. Idle timeout for the workers (proposed 15 min).
