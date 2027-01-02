# Shipping & Distribution

How Cecelia is packaged, installed, and updated for end users.

This is both a description of the current setup and a roadmap toward the target one. Parts of the
target (the graphical `constructor` installer, the desktop shortcut, in-app update) are not built
yet; those are called out as such. The dependency layer (Pixi) and the same-origin server are in
place. When you change install-related code (`pixi.toml`, `app.py`, the static-serving in
`api/src/server.jl`, the installer config), keep this document in sync.

---

## Target user experience

A biologist should be able to:
1. Download an installer for their platform
2. Run it — no terminal, no package managers, no manual dependency steps
3. See a Cecelia icon on their desktop
4. Click it to open Cecelia
5. Get a prompt when a new version is available and update it

This is the standard desktop-application experience. Every layer of the distribution stack exists
to achieve it — without adding a heavy GUI runtime (no Electron, no Tauri/Rust, no bundled browser).

---

## Stack

```
install.sh / install.ps1  (bootstrap installer — one command)
  ├── installs Pixi + Juliaup if missing
  ├── downloads the release bundle (app + prebuilt frontend) → ~/.local/share/cecelia
  ├── pixi install  +  julia --project=api instantiate   (provision the env on this machine)
  └── creates a desktop launcher → runs `pixi run app`

Desktop launcher → app.py  (Python, in the env)
  ├── starts → Julia API server (Cecelia.jl + HTTP/WebSocket) on :8080
  │               └── serves the built Vue frontend AND /api + /ws (same origin)
  │               └── spawns Python analysis subprocesses (Cellpose, btrack…) from the env
  └── opens → the user's default browser at http://localhost:8080
```

The window is just the **user's default browser** pointed at `localhost:8080` — no bundled WebView,
no second language. The "installer" is a small **bootstrap script** (`install.sh` / `install.ps1`)
that provisions the env with Pixi + Juliaup; the "shell" is `app.py`, a tiny Python launcher in that
same env.

**Why this shape.** The hard part of distribution is provisioning the multi-GB Julia + Python(+CUDA)
environment on the user's machine; Pixi (env) + Juliaup (Julia) solve that reproducibly, and `app.py`
+ the server serving its own frontend gives the window for free. We don't compile native per-OS
installers: the release **bundle is OS-independent** (the prebuilt frontend is static; Julia/Python
are provisioned per-OS at install), so only the install *script* differs per OS. A fully-graphical
double-click installer (e.g. conda `constructor`) is a possible later polish — its cost is per-OS
conda packaging work; the bootstrap script is the v1. The one tradeoff vs a graphical installer: a
single terminal command at install time (like Miniforge/conda itself).

---

## Runtime flow (every launch)

```
User clicks the desktop icon
  → the desktop launcher runs `app.py` (in the env)
  → app.py spawns the Julia server (`julia --project -t auto src/server.jl`, production mode;
    `-t 1` when Settings → Server → "Use all CPU cores" is off — see `_thread_args`)
  → Julia loads Cecelia.jl, starts HTTP + WebSocket on :8080, serves frontend/dist + /api + /ws
  → app.py polls http://localhost:8080/api/health until {ok:true}
  → app.py opens the default browser at http://localhost:8080
  → Cecelia is running
  → User closes the launcher window → app.py asks the server to shut down (POST /api/app/shutdown),
    which stops its own children first; SIGTERM only if that fails → clean shutdown
```

**Why the launcher asks rather than just SIGTERMs.** The server is the parent of two resident
processes — the task-preview worker (:7656) and the Pluto notebooks server (:7660) — and they are
grandchildren in their own process groups, so killing the server leaves them running. That is not
merely untidy: the preview worker holds a warm cellpose model's VRAM with nothing able to reach it,
and an orphan gets silently **adopted** by the next launch, which is how a worker running stale code
can outlive several restarts. `POST /api/app/shutdown` already stops both (it is the in-app Quit
path), so the launcher reuses it instead of carrying a third copy of platform-specific port-killing —
the other two live in Julia's `_kill_listeners_on_port` (in-process) and `api/portkill.jl` (outside
the package: `api/dev.jl` and every `pixi run stop*` task). Asserted by *"shutdown stops EVERY
resident child"* in `api/test/runtests.jl`, which covers both supervisors and checks the ORDER (a
graceful attempt after the terminate would be pointless).

**And asking is not enough on its own — the fallback has to escalate.** A SIGTERM does not stop a
Julia server whose worker threads are inside a non-yielding region (codegen, a blocking `ccall`): it
prints every thread's backtrace and keeps running, still holding its port. So every stop path goes
SIGTERM → SIGKILL → *verify the port is free* (`app.py` waits 10 s then `kill()`; `portkill.jl` waits
1.5 s then SIGKILLs and confirms). Why, with the measurements: `docs/DEV.md` → *Stopping the app*.

The same-origin design (server serves the frontend) is what removes all the friction: the frontend
calls `/api/...` and `ws://<host>/ws` relatively, so it works identically whether served by Vite in
dev (:5173, proxying to :8080) or by the Julia server in production (:8080). No CORS, no API-base
configuration, no second process for the user.

**Plain HTTP/1.1 by default; HTTPS + HTTP/2 is an opt-in.** Resolution order (`Cecelia.tls_desired`
in `app/src/config/tls.jl`): `CECELIA_TLS` env → `[tls].enabled` in `custom.toml` (the
Settings toggle) → off. HTTP/2 was the default in installed apps to escape Chromium's
6-connections-per-origin queue on HTTP/1.1, back when a brick took 200–300 ms to read. With reads at
10–15 ms the queue no longer limits loading, and measured in Chromium HTTP/2 is the slowest option:
a 256-brick scrub at 16 in flight takes 2.5 s over HTTP/2 against 1.6 s over plain HTTP/1.1, and
small API calls during the scrub wait ~40 ms vs ~70 ms — not a difference anyone sees. Part of the
gap is an HTTP.jl 2.8.0 limit (each HTTP/2 send is capped at one 64 KB frame); even patched, HTTP/2
stays behind. Numbers: `docs/todo/WEBGPU_UPLOAD_PATH_PLAN.md` → U4 outcome. Nothing else needs TLS
on loopback: `localhost` is a secure context for WebGPU, and the API-token cookie adds `Secure`
only over HTTPS.

`api/src/tls.jl:ensure_dev_cert` generates a 365-day self-signed cert at
`<config_dir>/tls/{cert,key}.pem` via the system `openssl` binary (idempotent: existing files
are reused; delete both to rotate) when TLS is on. ALPN advertises `h2` then `http/1.1`; Chromium
picks h2. If `openssl` is
missing on `PATH`, the server logs `HTTP/1.1 — TLS wanted but cert unavailable` and starts
cleanly on plain HTTP — the default never blocks launch. `api_diagnostics` reports the
actual protocol as `protocol` (either `HTTPS/HTTP2` or `HTTP/1.1`) separately from
`tlsDesired`; Settings → Server shows the preference and Settings → Diagnostics the protocol. The reason we skipped mkcert (warning-free
but bundles a third-party binary and writes the OS trust store during install) is documented
in the top comment
of `tls.jl`; revisit if the one-time click-through becomes a support problem.

### First-run configuration (setup wizard)

An installed app has no `custom.toml`, so on first launch the backend reports `setupRequired` (via
`/api/diagnostics`) and the frontend redirects to a `/setup` wizard that asks only for a projects
directory, then writes it to the user's `custom.toml`. **Config is always per-user and lives at a
fixed location — `~/.cecelia/custom.toml`** (`%USERPROFILE%\.cecelia\custom.toml` on Windows) —
resolved by `Cecelia.config_dir()`, which never depends on install scope (so per-user vs system-wide
install needs no config-path changes — see *Install scope* below). In a dev checkout,
`CECELIA_DEV_DIR`/`.env` overrides that to the dev dir. The wizard removes the old terminal-editing
barrier for non-technical users. Full design: `docs/todo/ONBOARDING_PLAN.md`.

---

## Components

### Pixi / conda environment
The engine env (Julia + Python analysis stack + frontend build deps). Managed by `pixi.toml` /
`pixi.lock` in dev; the installer ships the resolved env. See **Engine Python environment** below.

### `app.py` launcher
The single entrypoint behind `pixi run app` and the desktop shortcut. Starts the server, waits for
`/api/health`, opens the browser, and shuts the server down when closed. Pure Python, runs in the
env. ~70 lines, no logic beyond launch/health/open/teardown.

### Julia server serves the frontend
`api/src/server.jl` serves `frontend/dist` for any non-`/api` GET (with SPA fallback to
`index.html` for client routes), alongside `/api/*` and `/ws`. Build the frontend with
`pixi run build` first. In dev you still use the Vite server; if `dist/` is absent the static
handler no-ops and requests fall through to the API router.

### Installer scripts + release bundle
`install.sh` (Linux/macOS) and `install.ps1` (Windows) **are** the installer: they bootstrap Pixi +
Juliaup, download the release bundle, provision the env, and create the desktop launcher. The bundle
(`cecelia.tar.gz`) and the scripts are published as **GitHub Release assets** by
`.github/workflows/release.yml` on each `v*` tag. See **Building & releasing** below.

---

## Building & releasing

`.github/workflows/release.yml` runs on a `v*` tag — one `ubuntu-latest` job, because the bundle is
OS-independent:
1. `npm ci && npm run build` → prebuilt `frontend/dist`.
2. `tar` a portable bundle `cecelia.tar.gz` (api, app, **pluto**, **preview**, **mcp**, **python**
   (the `cecelia` helper package), scripts, app.py, pixi.toml, pixi.lock, frontend/dist, install
   scripts, README, LICENSE, THIRD_PARTY.md, docs). It excludes
   `.pixi`/`node_modules`/`.CondaPkg` — those are provisioned/regenerated on the user's machine.
   The bundle is **~6 MB** (frontend/dist dominates).

   **The list is an allow-list, and that is the trap.** A directory the running app needs is absent
   from every stable install the moment nobody names it here — while the `dev` channel, which ships a
   whole branch archive, keeps working, so nothing in development shows the gap. It has bitten once
   already (#540: `pluto/` was missing, `api/src/notebooks_api.jl` includes `pluto/sysimage_stamp.jl`
   at server load, and every v0.1.1 install died on first launch; `preview/` and `mcp/` were missing
   too and fail quieter — no preview worker to spawn, an observer registered against a directory that
   isn't there). What must ship and why:

   | Path | Needed for |
   |---|---|
   | `python/` | `run_py` resolves helper modules under `python/cecelia/`, and the editable `cecelia` dep points there — without it every Python task fails |
   | `pluto/` | `api/src/notebooks_api.jl` includes `pluto/sysimage_stamp.jl` **at server load** — without it the API does not start at all |
   | `preview/` | the resident task-preview worker the backend spawns (`PREVIEW_WORKER`, :7656) |
   | `mcp/` | the observer MCP server, registered as `python -m cecelia_mcp.server` with `PYTHONPATH=<install>/mcp` plus `<install>/python` (for `cecelia.utils.loopback`) |
   | `scripts/` | the `pixi run models-fetch` / `ui-copy` tasks shipped in `pixi.toml` |
   | `LICENSE`, `THIRD_PARTY.md` | GPL-3 conveys with its license text and attributions |

   The load-bearing entries live in **`scripts/bundle_required_paths.txt`**, and two checkers read
   that one list:

   - `app/test/suite.jl` → `release bundle ships every runtime path` asserts each entry is covered by
     the tar list in the workflow, on every CI run — so a dropped path fails on the PR;
   - **`pixi run bundle-check`** packs the bundle the workflow describes, extracts it to a temp dir,
     and checks the entries are really in it and that both MCP servers import from it alone
     (`scripts/bundle_import_check.py`; CI runs the same import on a copy of what ships, and fails on a
     shipped file that imports an excluded folder: `mcp/tests/test_bundle_imports.py`).
     `pixi run bundle-check --launch` goes further and
     **boots the API server from the extracted tree** (isolated config dir, `:8099`, never `:8080`),
     waiting for `/api/health` — ~20 s, and the only check that catches a load-time `include` of a
     file the bundle forgot, which is exactly how #540 reached users. Worth running before a tag.
3. Publish a GitHub Release with `cecelia.tar.gz` + `install.sh` + `install.ps1` as assets, plus the
   user-docs pages as stamped PDFs in one `cecelia-manuals.zip` (every page `scripts/docshots/pdf.mjs`
   prints from the committed markdown, zipped by glob so a new page needs no workflow change) and the posters in A1 and A3 (`posters/`, without
   the ones that show something the version does not ship: `Poster.from`), for a facility to read and
   print before installing.

**bioformats2raw is NOT in the bundle.** The image-import binary (its `lib/` of Bio-Formats JARs +
native codecs) is ~190 MB — it would have dwarfed the ~6 MB of actual app. Instead `install.sh` /
`install.ps1` fetch the latest bioformats2raw release into `<install>/bioformats2raw/` at install
time (skipped if one is already on PATH), where `bioformats2raw_bin()` (config.jl) resolves it. Java
comes from the Pixi env, so only the JARs are downloaded. This also means the **`dev` channel now
gets bioformats2raw too** — the branch tarball never contained it (it's not in git), so before this
the dev channel had no working image import.

**bftools is NOT in the bundle either**, and is fetched the same way (~30 MB into `<install>/bftools/`,
`showinf_bin()` in `config/binaries.jl` resolves it). Used by the import wizard's pyramid-levels
advisor to peek dims on JVM-only formats (.czi/.nd2/.oir/.lsm/.oib/...) via `showinf -nopix
-omexml-only`. The download is soft-failing — a network error just logs a warning and the wizard
degrades to `unsupported` for those formats (the import default of 2 pyramid levels still applies),
so an offline install stays workable.

**Custom cellpose checkpoints are NOT in the bundle either**, and as of the cellpose 4 migration
they are not fetched at install time either: everything in
[`schienstockd/ceceliaModels`](https://github.com/schienstockd/ceceliaModels) is a cellpose 3
checkpoint, and v4 refuses to load one. The Julia resolver `cellpose_model_path(name)` (config.jl)
still mirrors bioformats2raw's bundled/override pattern —
`<install>/models/cellposeModels/` first, `<config_dir>/models/cellposeModels/` as a user override
slot — and `pixi run models-fetch` (`scripts/models_fetch.py`, `--ref` to pin) still works for
whenever there is a v4 set to fetch. What the installer DOES fetch is cellpose's own `cpsam_v2`
(~1.2 GB, HuggingFace → `~/.cellpose/models`, relocatable via `CELLPOSE_LOCAL_MODELS_PATH`) —
bigger than everything else here combined; the app re-fetches it at start if missing. See
`docs/SEGMENTATION.md` → *Model weights*.

Users bootstrap the installer from `raw.githubusercontent.com/…/main/install.{sh,ps1}` — **not**
`releases/latest/download/…`. GitHub's `releases/latest` endpoint only ever resolves to a
*non-prerelease* release, so while we're on release candidates (all `v*-rcN` marked prerelease) it
404s; the raw path on `main` is always available. `install.{sh,ps1}` then resolve the newest
published release themselves via the GitHub API (`/repos/…/releases`, newest first — *includes*
prereleases) and download that tag's `cecelia.tar.gz`. `CECELIA_VERSION=v0.1.0-rcN` pins a specific
tag. Since `v0.1.0` (2026-08-05) `releases/latest` resolves, but the installers keep the API-resolve path —
it also works in an RC-only state, so no installer change was needed. **One consequence worth knowing:
the installer therefore installs a prerelease** (newest by date), and so does the in-app updater (max by
version, and a prerelease outranks the release before it). `-rcN` is a label, not a quieter channel —
see `docs/RELEASING.md` → *An rc is not the quiet option*.
They then install Pixi + Juliaup if missing, run `pixi install` (which resolves the GPU variant
per-OS from `pixi.toml`'s platform-gated torch) + `julia --project=api instantiate`, and create the
launcher.
**First-run size:** the env is multi-GB and downloads at install time. `install.ps1` is authored but
**not yet verified on Windows hardware** — the first real test is a Windows machine / runner.

### Install channels (stable vs dev)

`CECELIA_CHANNEL` selects *what* the installer fetches; the provisioning (Pixi + Juliaup +
`julia instantiate`) is identical either way.

| `CECELIA_CHANNEL` | Source | Frontend | To update |
|---|---|---|---|
| `stable` (default) | newest tagged Release's `cecelia.tar.gz` | prebuilt (shipped in the bundle) | re-run installer / `pixi run update` / in-app Update |
| `dev` | `main` branch tarball (`archive/refs/heads/<branch>.tar.gz`) | **built locally** (`pixi exec --spec nodejs -- npm install && npm run build`) | re-run installer, OR flip Settings → Software → *Track main (dev builds)* and use the in-app Update button (same URL, same local build; Node comes via `pixi exec`, no system Node needed) |

> The dev-channel local build uses `npm install`, **not** `npm ci`: the rolldown native binding vite 8
> bundles with is an *optional* dep, and npm can silently skip it on Windows/macOS (a non-fatal optional
> download/cache miss, npm/cli#4828), leaving the build with "Cannot find native binding". `npm install`
> re-resolves optional deps for the host and is far less prone to it. `release.yml` keeps `npm ci`
> because it only ever runs on `ubuntu-latest`, where the current-platform binding installs reliably.

**Why a dev channel.** For **people who want to work ON Cecelia** — tracking HEAD without a tag being
cut every couple of days. It is *not* how end users run it: a biologist installs a tag, and the Node
requirement plus local frontend build make dev a poor fit for anyone not developing the thing. **It
has no users today**, and if it gains any they will be contributors. So don't reason about delivery
as though users are on it — a tag is the only thing that reaches them (`docs/RELEASING.md` → *the
consequence*).
GitHub
serves any branch as a tarball at `archive/refs/heads/<branch>.tar.gz` — no release, no asset upload —
so the dev path just points the *same* installer at that URL. `CECELIA_BRANCH` overrides the branch.

**GitHub API auth (`GITHUB_TOKEN` / `GH_TOKEN`).** Both installers resolve the dev commit / latest
release via `api.github.com` — anonymous, 60 calls/h per IP. If either variable is set it is sent as a
Bearer token (one helper per script: `gh_api` / `Invoke-GitHubApi`; a rejected token falls back to
anonymous). End users never need one; CI sets `GITHUB_TOKEN: ${{ github.token }}` on the install steps
of `verify-system-install.yml`, because shared runner IPs exhaust the anonymous limit.

**Node comes via `pixi exec`.** A release bundle ships a prebuilt `frontend/dist`; a branch archive
is source only, so the dev channel builds the frontend on the machine. Both the initial
`install.sh --channel dev` and the in-app dev-channel apply path invoke `pixi exec --spec nodejs --
npm install/build` — an ephemeral pixi env, ~40 MB cached in `~/.cache/pixi/` on first use, no host
Node required. That means a biologist who never installed Node.js can still take dev-channel updates.
The alternative — adding `nodejs` to the resident pixi env — would grow every install by ~40 MB even
for users who never apply a dev update, and (crucially) would chicken-and-egg the very upgrade that
delivers it: the frontend build runs *before* the app re-provisions the pixi env, so a
`nodejs`-in-pixi.toml would still be missing during its own delivery. Node stays on fnm in dev per
*Julia and Node are not in Pixi*. The multi-GB Pixi env is cached across re-runs, so a dev "update"
only re-downloads the few-MB source and rebuilds the frontend (seconds), not the environment.

**Provenance.** Both channels write `<install>/.cecelia-version` — the tag for stable, `dev @ <branch>
<sha>` for dev (the SHA resolved via the commits API) — so a bug report can name the exact state. The
server reads it back via `GET /api/diagnostics` (`_installed_version()`; a plain source checkout with no
such file reports `dev (source checkout)`) and it shows as the **Version** row in Settings → Diagnostics.

The branch archive wraps everything in one `<repo>-<branch>/` dir, so the dev extraction uses
`tar --strip-components=1`; the flat release bundle must not (it would hoist `api/`'s contents to the
root). This is the only structural difference between the two paths.

---

## Updates

| Path | Mechanism |
|---|---|
| Console | `pixi run update` → `pixi update` (refreshes deps within `pixi.toml` constraints, rewrites `pixi.lock`) |
| In-app — stable | Settings → Software → *Update to vX.Y.Z*. `/api/update/check` picks the newest GitHub release; `/api/update/apply` downloads `cecelia.tar.gz`, verifies it against the published `.sha256`, and stages it. Launcher applies the staged bundle on the next restart. |
| In-app — dev channel | Settings → Software → *Track main (dev builds)* toggle. `/api/update/check?channel=dev` compares the installed sha (from `.cecelia-version`) with the tip of `main` via the commits API. When behind, one compare call adds `behindBy` and `mergedPrs` (PR number + title from merge/squash commits), which What's New shows as "N commits behind, M PRs merged" plus a capped one-line-per-PR list in place of release notes; *View on GitHub* opens the compare page. Apply downloads `archive/<sha>.tar.gz`, unpacks it with `--strip-components=1`, and runs `pixi exec --spec nodejs -- npm install && npm run build` inside the payload — same shape as `install.sh`'s dev channel. Node/npm come from an ephemeral pixi env, no host Node required. |
| In-app — finishing | A staged apply/revert sets `pendingRestart` on `/api/update/check`, which suppresses `updateAvailable` (the files on disk are still the old build) and swaps the header badge for *Restart to update*. That button (also in What's New + Settings) calls `/api/app/restart` with `stopRunner: true` so the task runner comes back on the new code; it is disabled while a task runs. The dev-channel "at tip" test is a ≥7-char prefix match: in-app apply writes a short sha, `install.sh` a full one. |
| In-app — revert | Settings → Software → *Revert to previous version*. Each apply snapshots the files it's about to overwrite into `.previous-release/payload/`; revert stages a `.pending-revert` marker and the launcher moves them back on the next restart. Only ONE step of history is kept — a second apply discards the earlier snapshot. |

**Safety model.** The running server NEVER overwrites its own files. Apply and revert both write a
marker (`.pending-update` / `.pending-revert`) and stage a payload; the launcher (`app.py`) does the
move BEFORE the server starts, when nothing is using the files. Apply is refused in a dev/git
checkout (would clobber source) and refused for a `system` scope (admin-only — re-run the
install-system script).

**Release repo (planned cleanup phase):** updates and the installer will point at
**`https://github.com/schienstockd/cecelia`** as the canonical home of the *new* (Julia + Vue +
Python) package. The existing R/Shiny version currently at that name moves to
**`https://github.com/schienstockd/cecelia-legacy`**. This repo swap is a dedicated cleanup phase and
must precede wiring in-app update to a releases endpoint. GitHub Releases is the single source of
truth for version state; each release ships the platform installers as assets.

---

## Platform targets

| Platform | Installer format | Window | Status |
|---|---|---|---|
| macOS | `.pkg` (constructor) | default browser | primary target |
| Windows | `.exe` (constructor) | default browser | secondary target |
| Linux | `.sh` (constructor) | default browser | tertiary target |

### Install scope (per-user vs system-wide)

`CECELIA_INSTALL_SCOPE` selects where the app installs — same pattern as `CECELIA_CHANNEL`. The
install *script* is identical; only the location, the runtime home, and the shortcut differ.

| Scope | Linux | macOS | Windows | Needs |
|---|---|---|---|---|
| `user` (default) | `~/.local/share/cecelia` | `~/.local/share/cecelia` | `%LOCALAPPDATA%\cecelia` | nothing |
| `system` | `/opt/cecelia` | `/Applications/cecelia` | `%ProgramFiles%\cecelia` | root / Administrator |

```
curl -LsSf .../install.sh | CECELIA_INSTALL_SCOPE=system sh              # Linux/macOS, as the admin
# Windows: run an elevated PowerShell, then set $env:CECELIA_INSTALL_SCOPE='system' before irm|iex
```

**Shared runtime, per-user data.** In system scope the installer provisions Pixi, Juliaup **and** the
multi-GB env *inside* the install dir (via `PIXI_HOME` / `JULIAUP_DEPOT_PATH`), so every account shares
one runtime instead of reinstalling it. A generated launcher wrapper (`cecelia-launch.sh` /
`.cmd`, referenced by the all-users menu shortcut) exports those vars so any user's `pixi run app`
finds the shared env regardless of their own PATH. Crucially, **config and projects stay per-user** —
always `~/.cecelia/custom.toml` + the wizard-chosen projects dir — because `config_dir()` never depends
on install scope (see `docs/todo/ONBOARDING_PLAN.md` D1). So a shared workstation needs no per-user
setup beyond each user running the first-launch wizard once.

**Owned by the installing admin, not root** (Linux/macOS — `docs/todo/INSTALL_OWNER_UNINSTALL_PLAN.md`).
The installer runs as the admin. It uses `sudo` only to create the install dir (then `chown`s it to
the admin) and to write `/usr/share/applications/cecelia.desktop`. Under `sudo sh` it hands every
download and provisioning step to `$SUDO_USER`. Package caches therefore stay in the admin's home,
and nothing lands in `/root`. `PIXI_NO_PATH_UPDATE=1` keeps the admin's shell rc untouched. The
admin updates by re-running the installer, with no sudo once the dir exists.

**Every other account sees the install read-only — Julia's depot is stacked for that.** The launcher
(and `scripts/activate_juliaup.sh`, and `_find_julia` in `app.py`) sets
`JULIA_DEPOT_PATH=~/.cecelia/julia-depot:<install>/juliaup/depot:`. Each piece is load-bearing:
- the per-user writable depot comes first, because Julia writes compile caches and logs to the first
  depot;
- the shared depot follows;
- the trailing empty entry keeps Julia's bundled stdlib depot. Without it the stdlibs look
  uncompiled, and Julia dies precompiling them into the read-only depot
  (`EROFS … .ji.pidfile`, reproduced in a `bwrap` sandbox).

**The launcher runs `pixi run --as-is app`.** A plain `pixi run` takes a write lock on the env
prefix. On an install another account owns, it fails with `failed to acquire install lock …
Read-only file system`, before any Python runs. That broke the old root-owned layout too.
`--as-is` (= `--frozen --no-install`) skips the lock. The env was provisioned by the installer, and
updates re-run the installer.

**Updates on a system install are admin-only.** The app files are not the user's, so the in-app updater
refuses to self-update: the installer writes `.cecelia-scope` at the install root, `/api/update/check`
reports it, `/api/update/apply` returns 403 for a `system` scope, and Settings → Software (plus the
header badge) show an "updates must be run by an administrator (re-run the install-system script)"
note instead of the Update button. Re-running `install.sh` as root updates the shared install.

> **Verification status (2026-10-07).** The system scope on all three OSes is verified end to end in
> CI by `.github/workflows/verify-system-install.yml`, which runs whenever the install scripts
> change (macOS only on a manual run while [#3453](https://github.com/schienstockd/cecelia/issues/3453)
> is open). It installs from the branch as:
> - the admin on Ubuntu and macOS, both ways: as the admin, and via `| sudo sh`;
> - an elevated admin on Windows.
>
> It then checks:
> 1. ownership, and that nothing landed in root's home;
> 2. that a second, non-admin account can start the app against the install it cannot write, reaching
>    `/api/health` (23–53 s);
> 3. that the uninstaller refuses while that account is running it;
> 4. the uninstall itself: install and menu entry gone, settings kept, projects wiped.
>
> **Bugs the workflow found and fixed:**
> - The pixi env lock on a read-only env.
> - The unstacked Julia depot (EROFS).
> - A group-writable shared tree on Linux.
> - Root-only `TMPDIR` under `sudo` on macOS.
> - Hard-linked env files carrying the admin's private ACL on Windows (fixed with `icacls /reset`).
> - Two script-encoding traps: bash 3.2's `$VAR…`, and PowerShell 5.1 reading `.ps1` as Windows-1252.
>
> `test_shell_var_unicode_convention.py` guards the last two.
>
> **Still unverified:** Pluto notebooks for non-owners (`docs/TODO.md`), and real-hardware GPU
> paths, which CI runners can't cover.

---

## Engine Python environment (Pixi) — current state & non-obvious notes

Source of truth for how the Python env is wired *today*. Read before touching `pixi.toml`,
`python_bin_path()`, or `app.py`.

### It is the engine's env
The Python env lives at the repo-root **`.pixi/`** (managed by Pixi) and is shared by the whole
engine — cellpose, measure, btrack, the label-props writer, the task-preview worker, the observer MCP.

### The "run via `pixi run`" rule (no hardcoded env paths)
`pixi run <task>` prepends `.pixi/envs/default/bin` to `PATH`, so `python_bin_path()` needs no
`custom.toml` override — it finds the Pixi env python inside an activated run. **Always launch via
`pixi run`** (`dev`/`prod`/`app`) — launching `julia` directly outside the env makes subprocesses
fall back to system `python3` and fail.

`python_bin_path()` **resolves to an absolute path** (via `Sys.which`), it does not return the bare
config default. Two reasons the bare name wasn't enough:

- The string **escapes the activated environment.** The observer's plugin hands it to the user's own
  Claude Code (`claude plugin install --config python=…`), which launches it from a plain shell with no Pixi
  activation — where bare `python3` is the *system* python, with neither `mcp` nor `websockets`. The
  observer's tools failed to start in exactly the sessions one-click setup exists to enable.
- **Windows** conda/pixi envs ship `python.exe` and frequently no `python3` at all, so the name has to
  be tried per-platform (`_python_bin_candidates`).

An explicitly configured `dirs.python` **path** is still used verbatim. A deliberately configured
bare *name* is resolved but never substituted — falling back would run tasks under an interpreter
lacking the analysis deps and say nothing about why. Only the shipped default gets the fallbacks.

### Julia and Node are not in Pixi (deliberate, for dev)
Pixi scopes to the **Python** env. Julia stays on **juliaup + Manifest**, Node on **fnm**; `pixi run`
inherits PATH so both resolve. For the *shipped* installer, Julia (and the prebuilt frontend) are
baked into the conda env at build time — see **Building installers**.

`install.sh` reuses a Julia already on PATH, with one exception. On Apple Silicon, if that Julia is
an Intel build (it runs under Rosetta), the installer puts a native juliaup in `<install>/juliaup`
and leaves the user's Julia alone. Whenever `<install>/juliaup` exists it wins, with
`JULIAUP_DEPOT_PATH` pointed at it: `scripts/activate_juliaup.sh` (a pixi activation script) applies
that to every `pixi run` task, so `pixi run stop` from a terminal gets the native Julia too, and
`app.py`'s `_find_julia` applies the same rule for a launch that bypasses pixi. System scope uses the
same layout and always installs its own juliaup there, never the admin's Julia (that is per-user, so
other accounts couldn't run it). On Windows the Store/winget juliaup is per-user and can't go in a
chosen dir, and the MSI edits the system `PATH` (juliaup's README discourages it), so `install.ps1`
extracts juliaup's portable release archive (pinned, `CECELIA_JULIAUP_VERSION`)
into `<install>\juliaup\bin`; `cecelia-launch.cmd` puts that dir on `PATH`.

Without `<install>/juliaup`, `_find_julia` next takes the Julia the installer resolved, which both
installers record in `<install>/.cecelia-julia`, before trying PATH. The file is UTF-8 without a BOM
(`install.ps1` pins it rather than using `Set-Content`, which writes ANSI on Windows PowerShell 5.1).
Every reader decodes it as UTF-8 (the `.bat` under codepage 65001), and both Windows readers fall back
to the ANSI codepage for a record an older install wrote, so a non-ASCII profile path resolves to the
same Julia everywhere. `cecelia-launch.cmd` is written in the OEM codepage, the one cmd reads it in. The user-scope desktop entry and
`.app` start with the session's PATH (launchd's minimal one on macOS), which can leave out where that
Julia lives: a juliaup in `/opt/homebrew/bin` or `~/.local/bin` gets its `julia` beside it.
`scripts/activate_juliaup.sh` gives every other `pixi run` task (`prod`, `doctor`, `julia-instantiate`,
…) the same Julia, also ahead of PATH, because `Pkg.instantiate` ran under it. It puts
`~/.cecelia/julia-shim/<cksum>/` first on PATH. That dir holds only a `julia` symlink, so the real dir
(e.g. `/opt/homebrew/bin` and its python) never shadows the pixi env. If the shim can't be written, the
script appends the real dir, and only when no `julia` is on PATH.

On Windows, `scripts/activate_juliaup.bat` applies the same order: it adds the install's juliaup and
depot, which system-scope terminal tasks otherwise miss outside `cecelia-launch.cmd`, and then the
recorded Julia. Symlinks need Developer Mode there, so the shim is
`%USERPROFILE%\.cecelia\julia-shim\julia.cmd`, which runs `%CECELIA_JULIA%`. install.ps1 records the
`julia` PATH offered, so the shim only comes into play once PATH's `julia` changes after install. When
it does, Ctrl-C in a terminal task ends with cmd's "Terminate batch job (Y/N)?".

### cellpose lives in TWO features, plus one add-on
`[feature.cellpose-dino]` (opt-in `cellpose-dino` env, every platform) is the default env plus Meta's
`dinov3`, for the `cpdino*` models. See `docs/SEGMENTATION.md` → *Cellpose-DINO models*.
`[feature.cellpose-v4]` (default env) carries `cellpose >= 4.2` (Cellpose-SAM, `cpsam_v2`).
`[feature.cellpose-v3]` (opt-in `cellpose-v3` env, `platforms = ["osx-arm64"]`) carries
`cellpose >= 3.1, < 4` for the `cyto2` / `cyto3` CNNs — Mac users get the fast path since v4 runs
slowly on MPS. `cyto`/`nuclei` are still refused (never shipped); `cyto2`/`cyto3` route to the v3
env's interpreter (`run_py(..., env = :cellpose_v3)`), never a silent fallback to v4. The v3 env
is a **non-default environment** — `pixi install` and app installers do NOT install it; users opt
in from the model dropdown's Install button, which POSTs `/api/system/envs/install` and shells
`pixi install -e cellpose-v3` as a jobs.jl-tracked background job. See
`docs/todo/CELLPOSE_V3_OPTIN_PLAN.md` and `docs/SEGMENTATION.md` → *Cellpose v3 (Mac-only opt-in)*.

Cellpose denoise was removed with the v4 move — the replacement is `cleanupImages.smooth`
(measured ~30× faster, fewer merged cells; see `docs/todo/SEG_QUALITY_PLAN.md`). For
dim/moving/3D data prefer `segment.coastal`.

### PyTorch is platform-gated
The cu124 wheel index carries only Linux/Windows wheels, so `torch`/`torchvision` are declared in
`[target.linux-64.*]` / `[target.win-64.*]` with that index and in `[target.osx-arm64.*]` from the
default index (MPS/CPU). A single global cu124 index would make macOS unsolvable.

### coastal is a commit-pinned tarball dependency (2026-08-05; tarball since 2026-10-06)
`coastal` (live-cell seg/tracking) is declared in `[pypi-dependencies]` as
`{ url = "https://github.com/schienstockd/coastal/archive/<sha>.tar.gz" }`. cecelia consumes its
model-free smoothing engine from `cleanupImages.smooth` (see `docs/todo/SMOOTHING_PLAN.md`).

**Why a tarball, not `{ git = ..., rev = ... }`.** It was a git dep until 2026-10-06. A git dep makes
pixi run the system `git`. On macOS `/usr/bin/git` is Apple's shim: until the Xcode licence is
accepted it exits 69 ("You have not agreed to the Xcode license agreements"), and accepting it needs
`sudo`. A lab Mac user without admin rights could not start the app after an env upgrade had to
re-fetch coastal. The archive URL pins the same commit, and pixi downloads it over HTTPS, so the
install needs nothing outside pixi. CI could not catch this: GitHub's macOS runners have the licence
accepted. To bump, replace the sha in the URL and run `pixi lock`.

It was previously omitted, and the stated reason was specific: it was an editable install from a
*non-git* sibling path (`~/cc-workspace/coastal`), so a committed lockfile could not fetch it. That
blocker is gone — the repo has a remote — so this was the "git dep (shipping)" option this section
already prescribed, not a reversal.

Two things to keep true:

* **Pin a commit sha, not a branch, in the URL.** `archive/refs/heads/main.tar.gz` would let the
  content change under the same URL, which is wrong for a reproducible build.
* **No `git` pypi deps** — for coastal or any other package — see above. (npm's `github:` deps are
  fine: npm fetches them as an HTTPS tarball and makes no `git` call.)
* **The source-level dependency direction stays coastal → cecelia.** coastal imports cecelia's IO
  helpers *lazily* and keeps `coastal/` array-only; this entry is only cecelia consuming coastal's
  algorithms, which import nothing from cecelia. Do not let it become mutual — coastal's CI installs
  base+dev only and will catch a stray `import cecelia` in `coastal/` (it did).

It adds `cma` and `hmmlearn` to the lock, and `opencv-python-headless`. No torch conflict: coastal
declares bare `torch` and cecelia's per-platform index entry wins.

### cvxopt is pinned from conda-forge (not PyPI)
`cvxopt` is a transitive dependency of `btrack`. PyPI ships **no macOS-arm64 wheel** for it, so a
PyPI-only solve falls back to the sdist and tries to compile the UMFPACK extension — which needs
SuiteSparse headers (`umfpack.h`) that aren't on a stock Mac, so `pixi install` fails during first
run (reported by a tester on macOS-arm64). It is therefore declared in `[dependencies]`
(`cvxopt = ">=1.3.1"`, conda-forge, prebuilt on every platform); pixi maps the conda package onto
btrack's PyPI requirement so it is never built from source. This pulls the SuiteSparse stack
(`libumfpack`, `suitesparse`, …) into the lock as conda packages.

### GPU / RAPIDS is parked (CUDA-only)
Leiden clustering ships CPU-only via `leidenalg` (cross-platform). The GPU backend (RAPIDS) is
CUDA-only and lives as a commented `[feature.gpu]` stub in `pixi.toml`; when un-parked it becomes a
separate env so non-CUDA platforms fall back to `leidenalg`. GPU is auto-detected at runtime, never a
task param (`CLAUDE.md`). See `docs/todo/CLUSTERING_PLAN.md`.

### Notebook Playground sysimage (`pluto/deps.so`)
The Notebooks feature (`docs/NOTEBOOKS.md`) runs Pluto in its own Julia env (`pluto/`, separate from
`app`/`api` — the API server must not carry the Makie plot stack). Makie's time-to-first-plot is
~20 s cold; a **PackageCompiler sysimage kills it** (measured 32 s → 7.6 s cold-start). Two builds,
both → `pluto/deps.so` (git-ignored, ~1.4 GB, ~10 min):
- **Dev** — `pixi run notebooks-sysimage` — deps only (Makie/CairoMakie/AoG/DataFrames/HDF5/HTTP/CSV),
  deliberately **excluding Cecelia** so Revise still hot-reloads it.
- **Release** — `pixi run notebooks-sysimage-full` — also bakes in `Cecelia` + `CeceliaNb` (code is
  frozen) for near-instant first plot AND first `pop_df`.

**End users never run either task.** An **Enable fast plots** button on the Notebooks page builds
`deps.so` in a background process (a banner explains the one-time slow-first-plot), so the
build-on-demand path works with zero packaging effort — it's the baseline. A sysimage can't be
committed or shipped as one universal
artifact: it's native code tied to the exact **platform/arch + Julia + package versions**. So each
build stamps `deps.so.stamp` (`{julia, hash(Manifest.toml)}`, `pluto/sysimage_stamp.jl`); after an
update the image is detected **stale** and rebuilt automatically, and `launch.jl` refuses to hand a
stale image to workers (a Julia-version mismatch would break them). *Optional* release optimisation
(`docs/TODO.md` → *Ship a prebuilt Notebooks sysimage in the bundle*): build the `-full` image per
platform in CI and ship it in the bundle so even the first
open is instant — it falls through to the on-first-run build wherever no prebuilt image is present.
Because the image is stamped, a shipped one that predates the user's Julia/deps still self-heals.

The Pluto server keeps its **secret token ON** (Pluto's secure default): it's a browser-reachable
code-execution surface, so the secret guards against other local sites/processes driving it (CSRF/RCE).
`launch.jl` writes the session secret to `<config_dir>/pluto/.plutosecret` (per user, never in the
install) and the API threads it into
the URLs. Do not bind it to a public host. Launched/stopped by port: `pixi run notebooks` (7660) /
`pixi run stop-notebooks`, and the app launches it via `POST /api/notebooks/launch`.

### Shipping precompiled Julia code — the CPU target is a fourth axis

**Anything precompiled on OUR machine and run on a USER's must set `JULIA_CPU_TARGET`.** Applies to
both kinds of precompiled Julia code — a PackageCompiler sysimage and a populated depot
(`~/.julia/compiled`).

The sysimage above is described as tied to *platform/arch + Julia + package versions*, and its stamp
records two of those (`{"julia": …, "manifest": …}`), with platform/arch implicit in a per-platform
bundle. There is a fourth axis nothing records: the **CPU microarchitecture**. Julia compiles to
native code and validates it against the running processor, so an image built on one machine is
rejected wholesale by a different one — silently, as a full recompile rather than an error:

```
Rejecting cache file ...\compiled\v1.12\Combinatorics\AwRuT_nmcDc.ji
  Reasons = "Unable to find compatible target in cached code image.
             Target 0 (znver3): Rejecting this target due to use of runtime-disabled features"
```

That is from CI, where restoring a cached depot across GitHub's heterogeneous Windows runners threw
away a healthy 261 MB cache and re-precompiled all 166 dependencies every run.
`.github/workflows/ci.yml` fixes it with a multiversioned target — a portable baseline emitted
alongside the fast paths, which is how official Julia binaries ship.

**Today the installed app is safe by construction, not by design.** `install.sh` runs
`Pkg.instantiate()` on the target machine, and `deps.so` is built on demand by *Enable fast plots*,
so every user's precompiled code is compiled on the CPU that will run it — which is why a Windows
user pays precompilation once at install and never again. Nothing currently ships prebuilt.

**The trigger to watch is** `docs/TODO.md` → *Ship a prebuilt Notebooks sysimage in the bundle* (build the `-full` sysimage per platform in CI and ship it
in the bundle). The moment that lands, or the constructor bundle carries a warmed depot, a
`native`-compiled artifact would be rejected on any user whose CPU differs from the build
machine's — recompiling on first run, or on *every* launch if the bundle is read-only, with nothing
in the logs that reads as an error. Build such artifacts with a multiversioned `JULIA_CPU_TARGET`,
and extend `sysimage_stamp.jl` to record it so a mismatch is detected rather than silently absorbed.

---

## Roadmap

**Phase 1 — done.** Pixi env (committed `pixi.toml`/`pixi.lock`, verified to build + import); `pixi
run` tasks replace the old shell scripts; the Julia server serves the built frontend at same-origin
`:8080` (verified); the `app.py` launcher + `pixi run app` exist.

**Phase 2 — installer + releases — done.** `install.sh` / `install.ps1` (bootstrap Pixi + Juliaup,
download the bundle, provision, add a desktop launcher) and `release.yml` (build bundle → GitHub
Release on `v*` tag). Linux verified; macOS/Windows scripts authored, to be confirmed on those OSes.

**Phase 3 — in-app update + release polish.** Repo migration (`schienstockd/cecelia` ← new package,
`…/cecelia-legacy` ← old R version); wire a Vue "Update" control + `/api/update` to check GitHub
Releases, update, and prompt restart (console `pixi run update` already exists). Optional: a
fully-graphical double-click installer (conda `constructor` / `pixi-pack`) if the one-time terminal
command proves a barrier for users.

**Possible future — Julia package registry.** Registering Cecelia.jl in the General Registry would
allow `] add Cecelia` for REPL-only users. Not a priority.

---

## Developer build

Setup steps (install Pixi/Julia/Node, `pixi install`, instantiate Julia, `npm install`) live in
`docs/INSTALL.md`. Day-to-day commands:

```bash
pixi run dev              # Julia API server, Revise hot-reload (development) → :8080
pixi run prod             # Julia API server, plain include (production)
pixi run frontend         # Vite dev server (hot reload) → :5173
pixi run build            # frontend → static assets (frontend/dist), required before `prod`/`app`
pixi run app              # one-click: start prod server, wait for /api/health, open the browser
pixi run update           # update the env to latest within pixi.toml constraints
pixi run stop             # stop backend/frontend by port (TERM → KILL → verify; exit 1 if stuck)
```

In dev you typically run `pixi run dev` + `pixi run frontend` (Vite, hot reload). To exercise the
shipped same-origin path, `pixi run build` then `pixi run prod` (or `pixi run app`) and use `:8080`.
Running through `pixi run` is what guarantees the Julia server's Python subprocesses use the Pixi env.

---

## Python environment

**Location:** the Pixi-managed env at the repo-root `.pixi/`. Don't reference an interpreter path —
launch via `pixi run`, which puts the env's `python3` on PATH (that's how the Julia server's
subprocesses find it). See `docs/SHIPPING.md`.  
**Add a package:** `pixi add --pypi <package>` (PyPI) or `pixi add <package>` (conda-forge), then commit
the updated `pixi.toml` + `pixi.lock`.  
**Where deps are defined (two files, disjoint sets — a dep is listed in exactly one):**
- **`python/pyproject.toml`** owns the **light IO tier** the `cecelia` package needs to *import*
  (`numpy`, `zarr>=3`, `dask`, `tifffile`, `ome-types`, `scipy`, `scikit-image`, `tqdm`). These reach
  an external `pip install cecelia` consumer (e.g. coastal). If importing `cecelia.utils.*` needs it,
  it goes here.
- **`pixi.toml`** owns everything else — the **heavy / conda / per-platform** deps only the full app
  needs (`cellpose`, `torch`, `anndata`, `scanpy`, `btrack`, `leidenalg`, `trimesh`, `pandas`,
  `websockets`; conda `python`/`openjdk`/`cvxopt`) — plus the editable
  `cecelia = { path = "python", editable = true }` dep, which pulls the IO tier transitively so the
  pixi env has everything. `pixi.toml` remains the single source of truth **for the pins it owns**;
  the IO pins are `pyproject.toml`'s.
  See [`docs/todo/PY_PACKAGING_PLAN.md`](todo/PY_PACKAGING_PLAN.md).

### Key version pins

| Package | Pin | Reason |
|---------|-----|--------|
| `cellpose>=4.2` | lower bound | v4 (Cellpose-SAM). v4 dropped `DenoiseModel`, the cyto*/nuclei zoo and v3-checkpoint loading — `cleanupImages.cellposeCorrect` was retired for it and `cleanupImages.smooth` covers the cleanup case. `cpsam_v2` weights (1.2 GB) are fetched by the installer (else at app start) from HuggingFace; `CELLPOSE_LOCAL_MODELS_PATH` can pre-seed them. See docs/todo/CELLPOSE_V4_PLAN.md. |
| `zarr>=3.0` | lower bound | v3 API: string keys only (`"0"` not `0`), `create_array` not `create_dataset`, `zarr.Array` not `zarr.core.Array`. `zarr_utils.py` is already updated. |
| `opencv-python-headless<5.1` | osx-arm64 upper bound | Pulled by cellpose + coastal. 5.1.0.95 has no macOS-arm64 wheel, so a Mac solve falls back to the sdist and compiles OpenCV (CMake + Apple clang, blocked until the Xcode licence is accepted). Lift once a 5.1.x `macosx_*_arm64` wheel is on PyPI. |

### GPU detection (cellpose tasks)
Auto-detected in Python — no user checkbox needed. Use the one helper, don't inline the branch:
```python
from cecelia.utils.gpu_utils import torch_device
use_gpu, gpu_device = torch_device()   # CUDA → MPS (Apple Silicon) → CPU
```
Do not add a `useGPU` param to task JSON or Julia handlers.

---

