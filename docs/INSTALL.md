# Cecelia Feijoa — Installation Guide

Supports: Linux, macOS, Windows. Designed to run natively on all three — no Docker.

Tested on: Ubuntu 24.04, NVIDIA RTX 2000 Ada (8 GB VRAM), driver 580 / CUDA 13.0.

---

## Prerequisites

- NVIDIA GPU with driver ≥ 525 (Linux/Windows) **or** Apple Silicon / Intel Mac
- Python 3.11 or 3.12 — system install is fine, uv manages the venv
- git
- curl (Linux/macOS) or PowerShell (Windows)

Check your driver version and max supported CUDA:
```bash
nvidia-smi          # Linux / Windows
```

---

## 1. Install Pixi  (dependency manager)

Pixi manages the whole Python analysis env from a single committed lockfile
(`pixi.toml` + `pixi.lock`) — one `pixi install` resolves and installs everything, no
manual pip/venv steps. (Pixi uses uv internally for PyPI resolution, so you keep uv's
speed.) It installs into `~/.pixi` and does not conflict with system Python.

**Linux / macOS:**
```bash
curl -fsSL https://pixi.sh/install.sh | bash
source ~/.bashrc   # or open a new terminal
```

**Windows (PowerShell):**
```powershell
powershell -ExecutionPolicy ByPass -c "irm -useb https://pixi.sh/install.ps1 | iex"
```

Verify:
```
pixi --version
# pixi 0.71.x or newer
```

---

## 2. Install Julia  (via juliaup)

juliaup is Julia's official version manager. It handles Julia upgrades cleanly
and works identically on all platforms.

**Linux / macOS:**
```bash
curl -fsSL https://install.julialang.org | sh -s -- --yes
source ~/.bashrc
```

**Windows (PowerShell):**
```powershell
winget install julia -s msstore
```
Or download the juliaup installer from https://julialang.org/downloads/

Verify:
```
julia --version
# julia version 1.12.x or newer
```

---

## 3. Install Node.js  (via fnm)

fnm (Fast Node Manager) is cross-platform — the same tool and CLI on Linux,
macOS, and Windows. Do not use nvm (Linux/macOS only).

**Linux / macOS:**
```bash
curl -fsSL https://fnm.vercel.app/install | bash
source ~/.bashrc
fnm install --lts
```

**Windows (PowerShell):**
```powershell
winget install Schniz.fnm
# then open a new terminal:
fnm install --lts
```

Verify:
```
node --version   # v24.x.x
npm --version    # 11.x.x
```

---

## 4. Python environment  (analysis stack)

One command resolves and installs the entire Python env from the committed lockfile —
Cellpose, btrack, scanpy, anndata, zarr, PyTorch and the rest. The right PyTorch build is
selected per platform automatically (CUDA cu124 on Linux/Windows, MPS/CPU on macOS); no
`--index-url` juggling.

```bash
# from the cecelia-feijoa project root:
pixi install
```

The env lives at the repo-root `.pixi/` — the engine's env, shared by every task the
backend spawns.

Verify the env and GPU:
```bash
pixi run python -c "import torch, cellpose; print('cuda', torch.cuda.is_available())"
# Linux/Windows + NVIDIA: cuda True   |   macOS: use torch.backends.mps.is_available()
```

> Always run the stack through `pixi run` (`pixi run dev`, `pixi run prod`, …) so the
> Julia server's Python subprocesses use this env. The design rationale — the cellpose-v4
> floor, the `coastal` commit-pinned tarball dependency, GPU/RAPIDS being parked, the run-via-`pixi run`
> model — lives in `docs/SHIPPING.md`, not here.

> **The installer downloads the segmentation weights.** Cellpose-SAM's `cpsam_v2` (~1.2 GB) comes
> from HuggingFace into `~/.cellpose/models`. If that fails (or `CECELIA_SKIP_MODEL_WEIGHTS=1` is
> set), the app fetches it at start as a visible background job. Set `CELLPOSE_LOCAL_MODELS_PATH` to
> point elsewhere, or to a pre-seeded directory on a machine with no internet access.

### Don't move or rename the checkout after installing

The Pixi env is **not relocatable** — `pixi install` bakes the absolute prefix into generated
files. Renaming or moving the checkout leaves them pointing at the old path, and nothing errors
loudly: console scripts in `.pixi/envs/default/bin/` get an unusable shebang, and
`etc/fonts/fonts.conf` points at font directories and a font cache that no longer exist.

If you move the checkout, rebuild the env from the committed lockfile:

```bash
pixi run stop          # the backend runs from this env
rm -rf .pixi
pixi install
```

Safe and reproducible — `pixi.lock` is committed, and nothing user-owned lives in `.pixi`
(projects, models and `bioformats2raw` all sit outside it). Verify:

```bash
grep -rIl <old-directory-name> .pixi/envs/default | wc -l   # expect 0
pixi run python -c "import cecelia.utils.zarr_utils"      # expect no output
```

The same applies to a **git worktree**: it is a different path, so it needs its own
`pixi install` (see `docs/DEV.md`).

---

## 5. Julia packages

From the project root:
```bash
pixi run julia-instantiate
# equivalently: julia --project=app -e 'using Pkg; Pkg.instantiate()'
```

Reads `app/Project.toml` and installs all Julia dependencies. Julia itself is provided by
juliaup (step 2), not Pixi.

---

## 6. Frontend dependencies

```bash
cd frontend
npm install
```

---

## First launch — projects directory

You don't need to hand-edit `custom.toml`. On first launch, if no config exists, Cecelia opens a
one-screen setup wizard in the browser that asks where to store your projects and writes it for you.
Config is per-user at `~/.cecelia/custom.toml` (`%USERPROFILE%\.cecelia\custom.toml` on Windows). To
move the projects folder later, edit that file or delete it and relaunch (the wizard runs again). To
use your own `bioformats2raw` instead of the bundled one, add
`bioformats2raw = "/path/to/bioformats2raw"` under `[dirs]` there; every setting is listed in the
bundled `app/config.toml`. In a dev checkout, `cecelia-feijoa/.env` (`CECELIA_DEV_DIR`) overrides
the config location to your dev dir. The *why*
and the config-resolution rules live in `docs/SHIPPING.md` and `docs/todo/ONBOARDING_PLAN.md`.

## Without the GUI — Claude in the terminal

Same install, different start command. Cecelia runs with no browser and Claude Code, in your terminal,
is the front end: you ask it to bring images in, run segmentation / tracking / behaviour, gate, and
report back. Needs the `claude` CLI installed and logged in.

```bash
cd <install dir> && pixi run chat                  # pick a project (0 = new one)
cd <install dir> && pixi run chat <projectUid>     # straight into one
<install dir>/cecelia-launch.sh chat               # system-wide install (.cmd on Windows)
pixi run console                                   # optional, second terminal: live task progress
```

On a fresh install it first asks where to keep projects (the GUI's first-launch wizard, in the
terminal). It uses the Cecelia already running for you if there is one, otherwise starts one (log:
`~/.cecelia/chat-server.log`) and stops it when you leave Claude. Segmentation correction, the
image viewer and movies still need the GUI; a project made this way opens in the GUI as usual. Design:
`docs/todo/HEADLESS_MODE_PLAN.md`.

## Monitoring tasks from a terminal

`pixi run console` in the install folder is a read-only terminal view of the task scheduler: what
is running, queued and finished, with the load on each pool. `-- --stream` gives an append-only log
instead. `Ctrl-C` closes it, and your tasks keep running.

## HTTPS + HTTP/2

Cecelia serves plain HTTP/1.1 on loopback by default. HTTPS + HTTP/2 is an opt-in: measured in
Chromium it loads the viewer's bricks slower, not faster (`docs/SHIPPING.md`). When it is on,
Cecelia shells out to the system `openssl` binary on first launch to generate a self-signed cert at
`~/.cecelia/tls/{cert,key}.pem`, and the browser shows a "Not secure" warning once; click through
and the exception is remembered per browser. Regenerate by deleting both files.

**Toggle** — Settings → Server (shown to the default profile) has a *Serve over HTTPS + HTTP/2*
switch. It is greyed out while off and can only switch HTTPS off (turn it on with `CECELIA_TLS=1` or
`[tls] enabled = true` in `custom.toml`); the current wire protocol shows as `h2` or `h1.1` under
Settings → Diagnostics. Switching
requires a server restart.

**Overrides.** `CECELIA_TLS=1` or `=0` in the environment overrides both the toggle and the
default for the session. If `openssl` is not on `PATH` (default on Linux + macOS; via
git-for-windows on Windows) the server logs `HTTP/1.1, no TLS` and starts cleanly on plain
HTTP — the click-through never blocks launch.

Under `pixi run dev`, Vite's proxy is HTTP/1.1-only both ways, so TLS earns nothing there even when
on. Set `CECELIA_TLS=1` against `pixi run prod` to exercise the HTTPS codepath from a dev tree.

## Shared / lab machines (system-wide install)

For one shared install serving every account, pass `CECELIA_INSTALL_SCOPE=system`. It installs to
`/opt/cecelia` · `/Applications/cecelia` · `%ProgramFiles%\cecelia` with a shared runtime; config +
projects stay per-user (`~/.cecelia`).

On Linux/macOS, run it **as your admin account, without `sudo`**. The installer asks for your sudo
password only to create `/opt/cecelia` and the all-users menu entry. The install is then owned by
that account: its downloads and caches stay in that account's home (nothing in `/root`), other
accounts get read-only access, and the admin updates it by re-running the same command.

```sh
curl -LsSf https://raw.githubusercontent.com/schienstockd/cecelia/main/install.sh | CECELIA_INSTALL_SCOPE=system sh
```

```powershell
# Windows, in an administrator PowerShell
$env:CECELIA_INSTALL_SCOPE='system'; irm https://raw.githubusercontent.com/schienstockd/cecelia/main/install.ps1 | iex
```

`… | sudo sh` also works: the installer hands the work to the account that ran `sudo`. The install
has to live outside a home directory, because Ubuntu's home dirs are private (`750`) and other
accounts couldn't reach it there. On Windows, run an elevated PowerShell. The install then belongs to
the Administrators group, the Windows convention for Program Files: every account can run it, and
an administrator updates it by re-running the installer elevated. See `docs/SHIPPING.md` →
*Install scope* for the full model and its verification status.

## Checking a release download

Every release file (`cecelia.tar.gz` and the install/uninstall scripts) carries a build-provenance
attestation: proof that exactly this file was built by this repository's release workflow from the
tagged commit. With the [GitHub CLI](https://cli.github.com/):

```bash
gh attestation verify cecelia.tar.gz -R schienstockd/cecelia
```

`cecelia.tar.gz.sha256` beside it only proves the download is intact; the installers and the in-app
updater check that one themselves.

## Uninstall

`uninstall.sh` / `uninstall.ps1` (in the install dir, and at the same raw URL as the installers)
removes the install, including the shared Pixi + Julia of a system install, plus its menu entry or
shortcut, the launcher logs and the Claude observer registration. **Your settings (`~/.cecelia`)
and projects are kept** unless you say otherwise. On a terminal it shows what it found, with sizes,
and asks. Deleting projects needs `delete` typed out.

```sh
sh ~/.local/share/cecelia/uninstall.sh                     # user install (or /opt/cecelia/uninstall.sh)
sh ~/.local/share/cecelia/uninstall.sh --wipe-settings --wipe-projects --yes   # no questions
curl -LsSf https://raw.githubusercontent.com/schienstockd/cecelia/main/uninstall.sh | sh
```

```powershell
powershell -ExecutionPolicy Bypass -File "$env:LOCALAPPDATA\cecelia\uninstall.ps1"   # -WipeSettings -WipeProjects -Yes
```

- **Projects are deleted one by one.** Only folders inside your projects dir that hold a
  `project.json` are removed. The projects dir itself is removed only if nothing else is left in it.
- **Never removed:** Pixi (`~/.pixi`), Julia (`~/.juliaup`, `~/.julia`), caches and Claude, because
  other software uses them. The summary lists the ones present, with sizes.
- **Shared machine:** removing a system install removes it for everyone. Other accounts' settings and
  projects are untouched. Each user can clear their own with `--data-only --wipe-settings
  --wipe-projects`.
- It refuses while Cecelia is running. Quit it first.

## Custom install location

`CECELIA_HOME=<dir>` overrides the default install directory in either scope — the whole runtime
(Pixi, Juliaup, the multi-GB env) lands inside it. Leading `~` / `~/…` (Unix) and `~` / `~/…` / `~\…`
(Windows PowerShell) are expanded by the installer, so quoted-tilde values still work.

```sh
# Linux / macOS — user scope, custom directory
curl -LsSf https://raw.githubusercontent.com/schienstockd/cecelia/main/install.sh | CECELIA_HOME=~/apps/cecelia sh

# Windows — PowerShell
$env:CECELIA_HOME='D:\apps\cecelia'
irm https://raw.githubusercontent.com/schienstockd/cecelia/main/install.ps1 | iex
```

The desktop entry (`cecelia.desktop`), `/Applications/Cecelia.command` and the Start Menu shortcut
all embed the resolved `INSTALL_DIR`, so they keep working when `CECELIA_HOME` is set — no manual
`cd` needed. Config and projects still live in `~/.cecelia`; only the install moves.

---

## Platform notes

### Windows path separators
Julia uses `joinpath()` throughout — never hardcoded `/` — so paths work on
Windows without changes. If you hit a path issue, report it as a bug.

### Windows subprocess signals
Task cancellation sends SIGTERM to Python subprocesses. Python on Windows handles
SIGTERM via its default handler (process exits cleanly). If a task does not cancel
within 5 seconds, Julia escalates to forceful termination.

### macOS GPU
MPS (Metal Performance Shaders) is the Apple Silicon GPU backend for PyTorch.
Cellpose 4.x supports MPS. Use `torch.backends.mps.is_available()` to check.

### macOS — where the launcher logs go

A `.app` launched from Finder / Dock runs headlessly on macOS: stdout and stderr have no terminal, so
a silent supervisor death (a reprovision that fails, a server that crash-loops past
`app.py:CRASH_LIMIT`, an update that leaves an unbootable tree) shows the user only
*"The application 'Cecelia' is not open anymore."* the next time they click the Dock icon — with no
cause anywhere.

`Contents/MacOS/cecelia` therefore redirects the whole session to `~/Library/Logs/Cecelia/launcher.log`;
the previous run is kept as `launcher.log.prev`, so a bad update can be diagnosed by diffing the two.
Console.app already reads from `~/Library/Logs/`, so a user can just open it there.

If a user reports Cecelia "won't launch" after an update, this file is where the answer is.

### Running on a remote server (SSH tunnel)

Cecelia can run on a headless Linux VM (e.g. Google Cloud Compute Engine) and be reached from a
laptop over an SSH tunnel. The install path is the same as a local Linux install; the differences are
sizing, one shell wrapper, and the fact that **the port must never be opened directly**.

**Security up front.** The HTTP/WS server binds `127.0.0.1` by default and has **no authentication**;
CORS is `*` and every route — projects, tasks, image data — is reachable to whoever gets a socket.
Anything you expose on a public firewall rule is world-readable and world-writable. SSH-tunnel it.
Do not set `CECELIA_HOST=0.0.0.0` and do not open TCP 8080 in the cloud firewall.

**VM sizing.**
- **Boot disk ≥ 50 GB SSD.** The pixi env (Julia + Python + torch/cu124) is a few GB, bioformats2raw
  adds ~190 MB, first-run cellpose weights add ~1.2 GB. GCE's 10 GB default fails partway through
  install.
- **`linux-64` architecture.** `pixi.toml`'s `platforms` list is `linux-64, win-64, osx-arm64` — no
  `linux-aarch64`, so ARM VMs (GCE `t2a-*`) will not solve the env. Use `n1-*`, `n2-*`, `e2-*`, `c3-*`.
- **NVIDIA driver ≥ 525** for the cu124 wheels. L4/T4/V100/A100 all work. Without a GPU cellpose
  silently falls back to CPU (see `torch.cuda.is_available()`), which is 50–100× slower — not an
  error, just slow. Verify with `nvidia-smi` before you trust segmentation timings.
- Start at ≥ 8 vCPU. First-run precompile on a 2-vCPU VM takes long enough to look hung.

**Environment adjustments.** After `install.sh` finishes:
- Re-source `~/.bashrc` (or open a new shell) — juliaup adds `~/.local/bin` to `PATH`, and `pixi`
  installs its own shim in `~/.pixi/bin` (added to `PATH` by pixi's installer). Without this,
  `pixi run app` won't find `julia`, and `pixi` itself won't be on `PATH`.
- `~/.cecelia/` is the default config + projects root. If the boot disk is small, mount a persistent
  disk and set `projects_dir` in `~/.cecelia/custom.toml` (or in the first-run wizard, which you
  reach through the tunnel).
- Leave `CECELIA_HOST` unset — the loopback default is what makes the tunnel model safe.

**Run under a persistent shell.** `pixi run app` is a foreground process supervising Julia; an SSH
drop kills it. Use `tmux` (or a systemd unit if you set one up):
```bash
tmux new -s cecelia
pixi run app        # Ctrl-b d to detach; `tmux attach -t cecelia` to come back
```
The startup will call `webbrowser.open()` and `xdg-open` will fail silently — that is expected on a
headless VM; you'll open the browser on the laptop side.

**Tunnel from the laptop.** Your Cecelia on the VM isn't always on 8080: when several OS users
share the VM, each takes its own port slot (8080 + 10 × N), and 8080 may be another user's. Read
your port from the lock it writes once it's running (`scripts/remote-launcher/cecelia-connect.sh`
does this for you):
```bash
ssh <vm> cat .cecelia/cecelia.lock     # "api_port": 8090 → use 8090 below (8080 if no lock yet)
ssh -L 8080:localhost:<api_port> <vm>
# then, in a laptop browser — the sign-in link, once per browser (Cecelia only answers its own user):
open "http://localhost:8080/api/auth?token=$(ssh <vm> cat .cecelia/api-token)"
```
Both files live in the VM's config dir, `~/.cecelia` for an install. A VM that runs Cecelia with
`CECELIA_DEV_DIR` set (exported, or in a clone's `.env`) writes them under that dir instead: read
them from there. The launcher only looks in `~/.cecelia` and, finding no lock, warns and keeps the
profile's port.

**Viewer.** The WebGPU browser viewer runs over the same tunnel — the headless VM does no rendering
of its own; everything paints on the laptop.

---

## Summary of installed versions  (initial Linux setup)

| Tool | Version |
|---|---|
| pixi | 0.71.1 |
| Julia | 1.12.6 |
| Node.js | 24.16.0 |
| Python (pixi env) | 3.12 |
| torch | 2.6.0+cu124 |
| cellpose | 4.2.1.1 |
| zarr | 3.2.1 |
| anndata | 0.12.17 |
| scanpy | 1.12.1 |
| leidenalg | 0.12.0 |
| websockets | 16.0 |
