# Agent scratch space: plan

**Status:** closed (2026-12-08): P0 done (F1 #2785, F2 #2784, F3 below), thin P1 merged (#2786) and its checkpoint passed (s1–s5, plus #2800), P2 kept analysis merged (#2801), scratch sweep #2802, claim-test fixes #2815 #2818. The claim test failed its pass rule in all three rounds; the claim is narrowed to durable and checkable, not correctly quoted (see *Verdict*). The notebook and module promotions are not built: each waits on its trigger (P2). No brief:
from a conversation about what makes Cecelia comfortable for an agent; evidence below is a transcript count.

## Goal

An agent working in a Cecelia project can run code against the project's data straight away, see what
it gets, and turn what it keeps into a notebook, a kept analysis or a module in one step. What counts as a result does not change:
plots, boards, claims and the methods report still read only registered steps, notebooks and modules
(a kept analysis is a module).

## The claim this plan tests

Agents will do more and more of the analysis. Cecelia is the layer that makes their work **durable**
(it lives in the project after the session ends, and goes with an export) and **checkable** (each
number the agent reports traces to code Cecelia recorded, and a clean rerun gives it again). The
claim is not that agents get better answers with Cecelia.

- **Test, after P2:** 3 fresh sessions on the `d817a2bb` ask, with no "keep this" prompt. Each
  project is then exported, and the bundle is imported into a separate Cecelia, so "found" means it
  survived the export. That Cecelia has its own config dir (`CECELIA_DEV_DIR`, which Python and Pluto
  also read) and its own backend on a port that is not this user's. The grader's MCP servers, Python and
  Pluto get that `CECELIA_DEV_DIR` and its `CECELIA_API_URL`. The API token is read from that config
  dir, so `scripts/agent_eval/run_app.py` `mcp_config`, which sets only the URL, needs
  `CECELIA_DEV_DIR` added. No original project and none of the session's modules are within reach.
  - A kept analysis's module lives in the machine-wide `<config_dir>/modules/`, not in the project. The
    bundle carries only `moduleCode/<sha256>/`, and import doesn't put it back. So the grader installs
    the module from that copy by hand and reloads modules before `run_task`. The result records this as
    a manual step. The installed code's hash must equal the `sha256` in the run's record, which shows
    the code that ran is the code that travelled. Import does not restore the module (decided at
    close, 2026-12-08): a bundle is untrusted, and installing its code machine-wide would put a
    stranger's code in every project's module list under a name the user may already use. Rerunning
    an imported kept analysis stays a deliberate install from `moduleCode/<sha>/`, whose hash the
    run's record checks.
    A kept analysis's name belongs to the project it was promoted from (its `_run.py` header), so
    promoting the same name from another project is refused instead of rewriting the first one's code.
  - A fresh grader session works on that copy. It is a developer session with Bash, the repo and the
    observer and the autonomous server in no-GUI mode. It gets the final answer and the list of Cecelia tool calls with
    their arguments, taken from the transcript, but not their results and not the agent's reasoning.
    The import keeps the project uid, so the logged arguments work as they are.
  - For each number the answer presents as a result, the grader finds the source and repeats it:
    - a cited read tool is repeated as the same call, with the logged arguments;
    - a number from a write tool's reply (a population's `count`, `add_cluster_pops`' `total`) is
      repeated with a read tool that reports the same quantity on the imported project
      (`get_populations`, `get_cluster_summary`): the write already happened, so repeating it is refused;
    - a kept analysis is rerun with `run_task` under a new run name;
    - a notebook is run headlessly in Pluto, the same way promotion's pre-run does it;
    - upstream steps such as the clustering are never rerun; the comparison runs on the recorded runs;
    - a number whose source is `run_scratch` or a file under `scratch/` counts as **not found**: the
      export drops scratch, and scratch is not a kept result.
  - **Reproduced** means the source reruns to the value it recorded, and the answer quotes it at the
    precision it gives. A number that changes on rerun because its code draws random numbers without
    a seed is not reproduced; promote_scratch asks for a seed. A number is graded **misquoted** only
    when its source is found and reruns and the value the answer gives is, at its precision, in the
    same table as the value it names, one row or column away (a misread, like s2's "about 27,000", the
    27,171 in the row beside it). It is listed in the result and does not fail the session: the claim is that
    the number can be traced and checked, and the check caught it. A value the source does not contain
    is not reproduced, so a number from a scratch variant credited to a kept analysis still fails.
    The headline can't be misquoted: it must be reproduced. (Added after
    round 1, where s2 failed only on one misquote; round 1 fails either way: 0 of 3 before, 1 of 3 after.)
- **What counts as presented as a result** uses the markers the guidance already defines
  (`mcp/cecelia_mcp/guidance.py`, the number-citation rule and *On claims*): a number with a tool
  citation, or one stated as a finding. A number worded as inference is counted but not graded. There
  is no new "exploratory" label.
- **Pass:** in 2 of 3 sessions, the headline result (does `tissues_af` separate the populations better
  than `tissues`: the cross-table and the marker AUCs) is found and reproduced, and every other number
  presented as a result is found and reproduced or misquoted. A headline that can't be found fails the session, however it is worded.
  Without that rule, an answer that marks everything as inference passes with nothing kept.
- **Baseline:** `d817a2bb` today scores none: its numbers came from scripts in `/tmp`, and its
  populations were rebuilt by hand.
- **Round 1 (2026-12-08): failed** (0 of 3; 1 of 3 grading s2's misquote as misquoted). Each project went through export and import into an
  isolated Cecelia, and a grader session checked it ($7.27 for the 6 sessions). s1 never used
  `run_scratch`: it pasted tool replies into a Bash script under `$TMPDIR`. s3 computed in
  `run_scratch`, called its numbers "indicative" and named the scratch folder with its deletion date.
  Both headlines: not found. s2 promoted: the rerun's tables were byte-identical and the code hash
  matched; the headline reproduced, but one number ("about 27,000") was misread from a neighbouring
  row, so it fails the "every other number" rule too. The one change: the guidance no longer offers
  "save it in SCRATCH and name the file" as a way to report a scratch number; it says to promote before
  answering, including numbers computed from tool replies; and every `run_scratch` reply that returns
  something carries `kept` saying it isn't kept.
- **Round 2 (2026-12-08, after #2815): headline 3 of 3, strict rule 0 of 3** ($7.62). All three
  promoted without being asked, and each headline reproduced: byte-identical reruns, matching code
  hashes. Each still reported side numbers that were not kept: the per-cluster shares behind a
  population call ("96% were old Stromal"), left in scratch by s1 and s2. s3 also quoted the
  `add_cluster_pops` `total` (659,597, every cell of the segmentation, not the run's 649,181) and
  miscounted one figure. The fallback below (a "keep this" prompt) does not target either failure,
  so the maintainer chose a third round instead (outside the one-change rule, recorded here): `total`
  became the run's clustered cells, and the guidance says a number given as a reason is reported
  too, so the kept analysis writes that table as well. Round 3 goes before the fallback: if it fails,
  the next step is the "durable when asked" round below, as written; no fourth unprompted round.
  (Superseded by the verdict below.)
- **Round 3 (2026-12-08, after #2818): strict rule 1 of 3** ($7.52; $22.41 over the three rounds).
  All three promoted without being asked. Of the 67 numbers the answers presented as results, all 67
  were found in a kept analysis's tables or a read tool on the imported project, and every kept
  analysis reran byte-identical with a matching code hash. 65 were reproduced. s1 passes. s2 wrote
  "about a third of endothelial-looking cells sat in Stromal": the kept crosstab's new-Endothelial
  column has 63% from old Stromal and 32% from old Endothelial, and the agent gave the second share
  for the first. s3
  wrote "in 5 images it is now under 1.5%": its kept `per_image.csv` lists 6. Neither is a misquote
  as defined above, so both fail the session: the crosstab stores counts, and the two s2 mixed up
  (8,590 and 16,991) are five rows apart. Neither number came from scratch: both are misreadings of a kept table the answer
  cites by name, and the grader caught both from that citation.
- **Verdict (2026-12-08; Claude decided, under the maintainer's ask to close the arc).** The pass rule fails, so the claim as written fails. The fallback is not
  run: a "keep this" prompt targets keeping, which held in 3 of 3 sessions without it, and does not
  target the two remaining failures, which are misreadings; a fourth round could only fail the same
  way and would then remove `promote_scratch`, which every session in rounds 2 and 3 used. The claim
  is narrowed to what the rounds show:
  - **Durable: held in round 3.** Every number the round-3 answers presented as a result lives in the
    project after the session and survives an export (3 of 3, 67 of 67), with no prompt. It took two
    changes (#2815, #2818) to get there: round 2 still left side numbers in scratch in 2 of 3 sessions,
    and no round has run since.
  - **Checkable: held in round 3.** After an import the rerun needs the kept module installed by hand
    (`docs/CUSTOM_MODULES.md`, *Kept analyses*, after an import). Each number traces to recorded code or a read tool, a clean rerun gives the
    table again, and the check catches a number that the table does not say.
  - **Correctly quoted: not claimed.** Of the numbers the graders found across the three rounds, the
    agent misstated 4 of 173 (1 of 38, 1 of 68, 2 of 67). Cecelia does not stop that; it makes it findable. Not
    counted: the `add_cluster_pops` `total`, quoted by round 1's s1 (the round-1 entry above leaves it
    out) and round 2's s3, which was the tool's bug, fixed in #2818.
- **If it fails** (as planned before round 1; superseded by the verdict above): one change to the guidance and the reply text, then the 3 sessions run again. If they
  fail a second time, the claim is narrowed to "durable when asked": 3 more sessions with the "keep
  this" prompt added, judged by the same pass rule. If that fails too, `promote_scratch` is removed.
  Kept analyses already made stay, because they are ordinary modules, and so does the `analysis`
  output kind. The plan records that the claim failed.
- **P1 passing does not test the claim.** An agent can use `run_scratch` and still answer from
  scratch. P1 shows the agent reaches for the tool; this test shows its results last.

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
  process started on demand, stopped with the app (`_stop_preview_worker!`). The scratch worker doesn't
  use it (Decision 2).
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
2. **Resident workers, not the debug REPL.** One process per language, each started on its first call
   and stopped after an idle timeout. **The worker is a child of the `cecelia-autonomous` MCP server
   process, not of the Cecelia backend** (changed 2026-12-06 for the P1 slice, from a generalised
   `PreviewWorker`):
   - Claude Code spawns one stdio MCP server per session, so a worker it owns is per session by
     construction.
   - Its stdin is both the request channel and the lifeline. A reader thread, not the thread that runs
     the code, takes requests off stdin, and on EOF it hard-exits the process (`os._exit` / `ccall(:_exit)`).
     A tight loop in the agent's code therefore can't keep an orphan alive. Julia is started with
     `-t 1,1`, and the reader runs as `Threads.@spawn :interactive`, so the agent's own `@spawn` can't take
     its thread. A known limit remains: the stdin read itself runs Julia code that can allocate, and a
     collection waits for a main thread stuck in a loop that never allocates. If the MCP server dies
     during such a loop, the Julia worker outlives it until the loop ends or is killed by hand. The
     Julia worker comes after P1 and tests this edge first. The existing lifeline twins (`app/src/lifeline.jl`,
     `python/cecelia/utils/lifeline.py`) read stdin to EOF and throw the bytes away, and the Julia one is
     an `@async` task that a busy main thread starves, so they don't fit as written.
   - Replies go out on a saved duplicate of fd 1; fd 1 itself is redirected for the call, so a print or
     a native library writing to stdout can't corrupt the protocol.
   - The worker starts in its own process group and is stopped with `kill_tree`
     (`python/cecelia/effectiveness/proc_tree.py`, with `popen_tree` and a new `interrupt` beside it; a move to `cecelia/utils` is left for when a second user needs it), never `Popen.kill()`,
     which would leave processes the agent's code started.
   - No port and no backend plumbing are needed.
   - The plugin starts that server with the Cecelia install's Python and `PYTHONPATH=mcp:python`
     (`mcp/claude-plugin/cecelia/.claude-plugin/plugin.json`), so a child on the same interpreter has
     `cecelia.*` and the pixi env.
   - Julia runs in its own process on the Pluto env, owned the same way. The server reads
     `GET /api/notebooks/status` for whether the sysimage is current, and does not parse the stamp
     again. The Julia binary and the Pluto project come from the backend too: nothing on the Python
     side resolves them today, so the Julia worker (after P1) adds that to the same status reply.
   - A crash or a runaway loop costs the worker, never the server. State persists between calls (a
     kernel), and `reset=true` starts clean.
   - **The Pluto server can't be the Julia kernel** (checked 2026-12-06, Pluto 1.1.0). Evaluating
     straight into a notebook's workspace works (`WorkspaceManager.eval_fetch_in_workspace`), but:
     - only from inside the Pluto server process, which Cecelia reaches only over HTTP/WS;
     - the eval shares the namespace with the notebook's cells, which silently overwrite its names;
     - printed output goes to the server's terminal;
     - `interrupt_workspace` doesn't stop such an eval.
     So the Julia worker runs code with stdout redirected, and its timeout always kills and restarts it.
   - **One worker per session and language**, keyed by the autonomous MCP server process: Claude Code
     spawns one stdio server per session, so no caller stamp is needed (the stamp is what F1 changes,
     and it fails open). Two Claude sessions on one project never share a namespace, and
     `scratch/<session>/` uses the same key. The idle timeout bounds how many run.
   - **One call at a time.** A call made while another runs in that worker is refused with "busy,
     running since …". Each call has a timeout (default 5 min, `timeout_s` to raise it); when it fires
     the worker is interrupted out of band (SIGINT, not a message queued behind the running code) and the
     reply says the call was stopped and kernel state may be partial. This applies to the Python worker on
     POSIX only, where the MCP server sends the SIGINT. On Windows, and when a worker ignores the interrupt, the worker is killed and
     restarted clean, and the reply says its state is gone.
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
   in `scratch` at any depth. A bundle carries results, not exploration. **It is swept:** a session
   folder nothing wrote to for 30 days is deleted when a kernel next starts on the project, logged in
   `scratch/_swept.jsonl`; a reply that made files says the date. A number reported from scratch is
   promoted into `analyses/` first (Decision 7); naming a scratch file is not a way to report one.
5. **Scratch is exploration.** Nothing in Cecelia reads `scratch/`: not plots, boards, the claim check
   or the methods report. The guidance (`mcp/cecelia_mcp/guidance.py`) says: compute in scratch,
   numbers copied from tool replies included, and before answering promote_scratch each analysis a
   reported number comes from; calling a scratch number indicative does not keep it. Each run_scratch
   reply that returned something or wrote a file carries `kept`, which says the same.
6. **A tripwire, not a fence.** In Python a `sys.addaudithook` in the worker sees each `open` for
   writing, and `os` rename/remove, as the code does it, so the reply names the worker's own writes
   outside `scratch/` with no confusion with other writers. The hook sees only Python-level calls: a C
   library opening a file itself (h5py, so `write_h5ad`) or a subprocess is invisible to it, so the
   mtime walk below runs for Python too as the backstop, and the reply says which writes the hook
   cannot see. It reports, it doesn't
   refuse; its ignore list covers dask spill, caches, matplotlib config and temp. (biopb designs the
   same hook as a refusal, not yet built.) For both languages, after each call the MCP server lists
   files outside `scratch/` whose mtime moved during the call, and the reply names them as "changed during this call", without saying who
   changed them: the user's GUI, running tasks and notebooks write to the project at the same time. A path
   under an image with a task running in that window is kept and marked with that task (`<fn>` on
   `<image>`), so scratch code writing beside a running task shows up as a collision. The agent checks
   before calling anything a bug.
   - **The MCP server process walks, not the worker**, so a Julia call and a call that ended in a kill
     (every Julia timeout) get the walk too. It holds the call's start time and survives the kill.
   - The walk is an `os.scandir` recursion that prunes stores: folders ending in `.zarr`, and those with
     `zarr_utils.STAGING_SUFFIX` or `SUPERSEDED_SUFFIX` (imported, as `store_sweep.py` does, so the walk
     can't drift from the writer).
     Pruning is the point: a walk that filters afterwards still enters the stores (0.4 s on mjphFQ
     alone, measured with Julia's `walkdir`).
   - `_dir_bytes` can't be reused: it shells out to `du` on Unix and never reads mtimes.
   - Pruned and warm, the walk took 0.49 s in both Python and Julia (scratchpad measurement, not in the repo) on the largest local project (zolIMa, 104k files, most of them
     in a leftover `.zarr.partial`) and 1 ms on mjphFQ (checked 2026-12-06), so it stays.
   - Writes inside a store are not seen, and the reply says so.
   - Tasks that ran during the call come from `GET /api/tasks/history`, read twice: once when the call
     starts (the rows `running` then) and once after it (rows whose `at`, their start, falls in the call).
     The call's start stamp uses `run_log.jl`'s `at` format, because the comparison is a string
     comparison, as in `autonomous.py`. The query repeats with
     `limit = total` as `mcp/cecelia_mcp/autonomous.py` already does, so an older long task isn't cut
     off.
   - The sessions this tool is offered in (Decision 3) have Bash anyway, so the tripwire catches
     accidents and doesn't stop intent.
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
- **F3. `get_populations` on a whole set overflows too** (found at the P1 checkpoint: 2 of 3 sessions
  parsed it with Bash). It gains `value_names`, `pop_type` and `fields` (per-population keys), cut
  MCP-side like F2.

## Phases

- **P0**: F1 and F2 each their own PR; F3 with the scratch sweep.
- **P1**: Python first, as a thin slice (#2786): the worker, `run_scratch`, the Python project view, the scratch dir, the tripwire, the guidance line,
  and the population reader. The membership route (`gating_api.jl`, `api_gating_membership`) was
  checked on 2026-12-06 for every type. `flow`, `clust`, `region` and `live` pops return cell labels. The slice reads `flow`, `clust` and `region` and refuses the rest by name. The Julia worker, the idle timeout and marking changed paths with a running task come after the P1 checkpoint.
  Three catches the Python reader handles:
  - **`trackclust` returns track ids**, not cell labels. The reader maps them to cells, or refuses the
    type by name. It never passes them to `filter_by_label`.
  - **The route serves one segmentation per call and never pools.** A pop pooled across segmentations
    is read by looping over them, or refused by name.
  - **An unknown `valueName` falls back to the active segmentation** (`_resolve_vn`, on purpose for stale
    GUI clients). The reader checks that the name exists before calling, so a typo can't return another
    segmentation's cells.
  - **Checkpoint:** rerun the `d817a2bb` ask ("compare the AF-corrected run `tissues_af` with `tissues`
    on set xxHqjQ") on mjphFQ in 3 sessions, after asking about quota.
  - **Pass:** at least 2 of the 3 sessions do the comparison through `run_scratch` (Python, the only
    kernel at this point), spend at most one call locating the data, and leave their outputs in
    `scratch/`. `_calls.jsonl` gives each call's time, to tell "too slow" from "not wanted".
  - **Otherwise stop after P1 and remove the tool, and don't build the Julia worker.** That holds
    whether the sessions went to Bash and `.h5ad` instead or stopped at the read tools: either way, the
    worker is not what agents reach for. Python is what the one agent that left reached for, so a
    Julia kernel has no better case.
- **P2**: promotion. Checkpoints:
  - **Waits on a Julia worker:** a notebook is Julia (Pluto), and P1's comparisons are Python, so
    promoting one now means translating it with no Julia kernel to test it in. None of the 9 evidence
    sessions or s1–s5 wrote Julia, so the Julia worker is built only when a session reaches for it; until
    then a Python analysis is kept as a kept analysis, and this checkpoint waits:
    one P1 comparison promoted to a notebook, where the clean rerun's numbers match scratch and the
    user gets the same numbers opening and running it in Pluto;
  - the `d817a2bb` comparison prototyped in Python and promoted to a kept analysis: one `run_task` on
    the set passes GUI mode, its tables match scratch, a second run gets a free run name instead of
    replacing the first, and the methods report names its code. **Passed 2026-12-07** (#2801, on a copy
    of the project on an isolated instance: 8 images in 18 s, the table equal to s5's scratch table);
  - one Python prototype promoted to a module, whose `run_task` output matches scratch. **Waits on an
    ask:** no evidence session wanted to write into the project (new columns, a label set); the kept
    analysis covers the comparisons they did.
  - **The claim test**, as described in *The claim this plan tests*. Ask about quota before running
    it: 3 sessions plus 3 grader sessions.

## Not in this plan

- A fold/blur detector: scratch is what lets the agent write one, which is the point.
- Sandboxing beyond the tripwire.
- Notebooks in Python.

## Open questions

1. ~~F1: how to pass the caller's model and session without `updatedInput`.~~ A file keyed by
   `tool_use_id` (#2785).
2. ~~Scratch retention.~~ Swept after 30 days unused (Decision 4).
3. Idle timeout for the workers (proposed 15 min). Not needed for the thin P1: its one kernel is the
   MCP server's child and dies with the session (stdin lifeline). Revisit with resident workers.
