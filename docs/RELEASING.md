# Cecelia Feijoa — Releasing

*When* to cut a release and *what a version means* — the policy. For the tag **mechanics** (branch +
PR, tag off `main`, prerelease suffix) see [`docs/DEV.md`](DEV.md) → *Releases*; for the build/update
**pipeline** see [`docs/SHIPPING.md`](SHIPPING.md); for the durable ledger of coarse shippable states
see [`docs/MILESTONES.md`](MILESTONES.md).

## The shape of this project

Development is **solo and demand-driven**: the maintainer dogfoods Cecelia on their own images and fixes
things as they hit them, plus the occasional ad-hoc request ("here's my image, make it do X" → implement
→ ship). There is **no schedulable feature roadmap** to release against. So the cadence is a
**time-boxed heartbeat + event triggers** — not "release when phase N is done".

Two install channels exist (see SHIPPING.md), but **only one of them has users**:

- **stable channel = a tag.** This is how *every* real user installs. Biologists do not install from
  a branch, and there is no reason they should — the dev channel builds the frontend locally (Node
  is fetched via `pixi exec`, no host requirement, but a stable install is still zero moving parts
  by comparison).
- **dev channel = `main` HEAD.** This is for **people who want to work ON Cecelia** — contributors
  tracking HEAD, not people using it to analyse images. **It has no users today.** That may change
  if the project picks up contributors; if it does, they are still developers, not the audience a
  release is cut for.

**The consequence, and it is the one that matters:** *a tag is the only thing that reaches a user.*
Nothing merged to `main` is available to anyone doing science with Cecelia until it is tagged. So
untagged work is not "already shipped to testers" — it is undelivered, and the gap grows with every
merge.

> This paragraph used to say the opposite — that new features "do not need a tag to reach testers", so
> *"we added a bunch of stuff"* was not a reason to release. That inference rested on a dev channel
> nobody uses, and it produced the wrong call in review at least once: an accumulated 281-commit gap
> was waved off as already-delivered when in fact no user could see any of it. If dev ever does pick
> up contributors, that still doesn't revive the argument — a contributor on HEAD is not someone a
> release is cut for.

## Three things, one mechanism

A `v*` tag fires `release.yml` (bundle + GitHub Release), so a tag *is* a release event. The
conceptual split:

| | What it is | When |
|---|---|---|
| **release** `v0.1.0` | **the default.** A version a user installs and can name | the heartbeat, and any fix a user is waiting on (bump the patch) |
| **rc tag** `v0.1.0-rcN` | a build you intend to **soak before promoting** | bracketing a risky refactor; a candidate you will re-cut as a release |
| **milestone** (M-entry) | a coarse "shippable state" note in MILESTONES.md | only at big boundaries (a capability lands, v1.0 freeze) — **not** every tag |

**Prefer a plain release.** The rc ladder was the default for nine tags and never converged, because
none of them were candidates *for* anything — they were snapshots wearing a candidate's label, while
being the only thing users could install. A prerelease also flags "don't rely on this" to the exact
people relying on it, and GitHub's `releases/latest` never resolves while every tag is a prerelease.
If a user hits a bug you have already fixed, that is a **patch release** (`v0.1.1`), not an rc.

### An rc is not the quiet option — both channels ship it

The distinction is **intent, not size**. Nothing mechanical makes a prerelease safer, and it is worth
knowing exactly what `-rcN` does and does not change before reaching for it.

| Tag | in-app updater | `install.sh` one-liner |
|---|---|---|
| `v0.1.1` | offered | installed |
| `v0.1.1-rc1` | **offered** | **installed** |

- **The updater does not filter prereleases.** `api_update_check` (`api/src/update_api.jl`) skips only
  *drafts* and takes the max by `VersionNumber`. A prerelease sorts below its own release but *above* the
  previous one, so `v"0.1.1-rc1" > v"0.1.0"` — every install already on 0.1.0 is offered the rc.
- **Neither does the installer.** `install.sh` deliberately does **not** use `releases/latest` (that
  404s while every tag is a prerelease, which was true for nine tags). It calls `/repos/…/releases` and
  takes the first `tag_name` — the newest *published* release, prereleases included.

So `-rcN` buys you the GitHub prerelease label and a "don't rely on this" signal, and nothing else: the
build still goes to everyone, both to existing installs and to the next person who runs the one-liner.
Two consequences:

1. **An rc is not a safety valve.** If the hesitation is "this might break someone", a prerelease does
   not achieve that. Cut nothing, or cut a release you are willing to stand behind.
2. **An rc must actually be promoted.** It only earns the label if re-cutting it as `vX.Y.Z` is a real
   plan with an end — otherwise it is another snapshot wearing a candidate's label, which is exactly how
   the nine-tag ladder happened.

**Wanting a rollback anchor before a risky change is a plain release cut *before* the merge** — already
one of the event triggers below — not a candidate published after it.

> **Latent inconsistency, if you ever backport.** The two paths order releases differently: the updater
> takes the max **by version**, the installer takes the newest **by date**. Publish `v0.2.0` and then a
> `v0.1.2` patch off an older line, and a new install gets `v0.1.2` while an existing one is offered
> `v0.2.0`. Nothing today does this — pre-1.0 the heartbeat only ever moves forward — but the two are not
> the same rule, and only one of them is version-aware.

## The semi-schedule (heartbeat)

**Cut a tag roughly every ~2 weeks** off green `main`, *if* there are meaningful new commits (skip a
cycle if nothing changed). This is the whole schedule. It gives you:

- a **rollback anchor** that's never more than ~2 weeks / a handful of commits stale, and
- a fresh **stable** channel without having to think about it.

> Why a heartbeat and not "tag when a feature lands": the stable↔dev gap once grew to **152 commits**
> past a tag with no anchor. A calendar heartbeat prevents that regardless of how lumpy the feature
> flow is.

**Event triggers** fire a tag *off-cycle*, on top of the heartbeat:

- **an ad-hoc request delivered** → tag it and hand that person that exact version;
- **before onboarding a new user** → so they don't start on a moving target;
- **before a talk / demo** → cut the demo build, then **freeze features** and fix only demo-blockers;
- **before/after a risky refactor** → a known-good bracket to roll back to.

## Versioning (pre-1.0)

- **Patch** (`0.2.x`) — the heartbeat, however large. Size is not a reason to bump: `v0.2.11` was
  147 PRs and stayed a patch. Changes that alter existing results go in the notes' *Read this first*
  section whatever the number is — the notes, not the version, carry that warning.
- **Minor** (`0.3`, `0.4`) — a **milestone**: a new kind of work Cecelia can now do, recorded as an
  M-entry in `MILESTONES.md`. `0.2.0` was the browser viewer replacing napari; the napari removal
  came with it rather than being the reason. Not "something was removed" and not "a format changed"
  — `0.1.3` and `0.2.5` changed store formats and stayed patches.
- `1.0.0` — the module functions **this** work needs are in, and a couple of external people use it
  without hand-holding.

> **1.0 is not R-parity, and deliberately so.** This used to read "R-parity and a couple of external
> people…", which set a bar nobody wants to clear: the old R app carries ~75 module functions across
> flow-cytometry import and gating sets, pixel/object classification, N2V model training, signal-peak
> analysis, HPC dispatch, and seven segmentation backends. This stack has ~25 and covers the spine —
> import → segment → track → measure → gate → behaviour → cluster → spatial — plus a good deal the R
> version never had (QC + cohort QC, chains, the analysis canvas, notebooks, the MCP observer, project
> bundles). Chasing the remaining count would mean porting things the maintainer does not use.
>
> So the 1.0 bar is **fitness for the science being done with it**, not feature-count equivalence, and
> a missing R function is a request-driven port (or a deliberate non-goal in `docs/FUTURE.md`) rather
> than a debt against 1.0. If a specific absent capability ever blocks real work, that's a TODO item
> on its own merits.

**Hard blocker before *any* external handoff:** a root `LICENSE` (GPL-3-or-later), third-party
acknowledgements, and no code under an incompatible licence. **Closed** (2026-12-20): `LICENSE`, `THIRD_PARTY.md`
and the `license` key in `app/Project.toml` are in place, and the Julia port of celltrackR (GPL-2
only) was replaced by a clean-room rewrite ([`docs/todo/MOTILITY_REWRITE_PLAN.md`](todo/MOTILITY_REWRITE_PLAN.md),
gate G8 of 0.3.0).

## Cutting a release — the short checklist

1. CI matrix green on `main` (all three OSes). While
   [#3453](https://github.com/schienstockd/cecelia/issues/3453) is open, pushes skip macOS: run
   `gh workflow run ci.yml --ref main` and wait for it. Do the same for `verify-macos.yml`,
   `verify-cellpose-v3.yml`, `verify-observer-plugin.yml` and `verify-system-install.yml` when what
   they cover changed since the last release. If an `update-deps` PR is open, either merge it
   (green) before cutting or leave it for the next release. Don't fold a lock refresh into the
   release commit: `pixi.lock` is what the release installs. See `docs/DEV.md` → *Dependency updates*.
2. Decide the version (heartbeat patch vs substantial minor; `-rcN` if you'll soak before announcing).
3. **Write the `CHANGELOG.md` section — this IS the release body, so it must land before the tag.**
   Rename `[Unreleased]` to the new version + date and write the notes in (see snippet below).
   `release.yml` extracts that section (`scripts/changelogSection.mjs`) and publishes it as the
   GitHub Release body; a **missing section fails the release build** rather than shipping an empty
   one. Feature bullets are written here, not between releases, so they can't drift from what
   actually shipped; *Read this first* lines are the exception, written in the PR that changes
   results (see *Regenerating the CHANGELOG section*).

   **The first release after the celltrackR rewrite** says in its notes that the port was replaced
   by a clean-room implementation (celltrackR is GPL-2 only) and that outputs did not change.

   **Check coverage against the merged PRs, not against the section.** Split the PRs since the last
   tag into batches of ~100 and have an agent per batch read each diff: does it change results on
   re-run, is it a user-visible feature or fix, and does the section say so? Recital's changelog
   check only sees a changed task default, so a reader or unit fix that changes results reaches
   *Read this first* only through this read.

   > This used to be `generate_release_notes: true` — GitHub's auto PR list. That list is also what
   > the in-app **What's New** modal renders, since the update check passes the release body through
   > as markdown, and 450 lines of `* title by @user in #N` told a user nothing they could act on
   > (the maintainer, 2026-08-10). Write for the person opening that modal: what changed for them, and what
   > they now have to decide. The commit log is one click away on the compare link appended below.
4. **Maturity sweep** (`docs/todo/FEATURE_MATURITY_PLAN.md` → *Promotion and demotion*, *Hand checks*).
   Run `node scripts/maturity_sweep.mjs <projects dir>… --cut <version>` over the projects where checks were recorded
   and paste its table into the release PR; the maintainer decides each row there, and only the
   maintainer changes a tier:
   - **Ready to promote:** rows suggesting `→ Beta` (checklist done, an item naming a test is ticked
     by that test, and a hand check) or `→ Tested?` (Beta, checklist done and evidence; Tested rests on
     tests, so the *Last hand check* column may be empty) (`frontend/src/lib/guides/maturityRecords.ts`,
     `unguided.ts`). A promotion to Beta writes `checkedBy` from the stamp the table shows.
   - **To demote:** confirmed wrong-result bugs since the last tag in a Tested feature — it drops to
     Beta in the fix PR until a test guarding that bug lands. The *Reports* column lists the "Something
     wrong?" issues naming each feature (open, or made after its last check; read through `gh`): rows
     reading `read #n — demote?` or `read #n first` are read before anything is promoted. A bug filed
     without that form's `Feature:` line is not in the column — the audit still reads the fixes.
   - **Stale hand checks:** Beta rows reading `no dated hand check`, `check is from <version>` or
     `check has no version — stamp a run`.
   - **New surfaces:** every `Added` bullet in this section names its tier in brackets at the end —
     `… (#N) (Experimental)`. New work starts Experimental unless its PR carried the evidence for
     more. The bullet budget includes the tag.
   - **Stale methods audits:** the section after the table names each step whose Methods text was checked against
     code that has changed since. Re-read that text against the code before the release, or file it.
5. Bump the version to this tag in the four files that carry it — the suite fails on divergence:
   - `CITATION.cff` (`version:` + `date-released:`) — the human-facing citation
   - `app/Project.toml` (`version =`) — read at runtime via `cecelia_version()`
   - `frontend/package.json` (`"version":`) — read by JS tooling and bundle metadata
   - `frontend/package-lock.json` (top-level `"version":` **and** `packages[""].version`) — npm
     rewrites the pair on install and CI would fail on the drift; bump both by hand to keep the
     next `npm ci`'s diff empty
   Then retake the posters' screens on an isolated instance (`user-docs/shots/README.md` → *Posters*:
   `doc-fixture`, which copies the movies again (14 GB), `doc-shots -- --only poster-<id>`,
   `doc-images`, `doc-posters`) and look at each one. The version a poster prints is the one its screens were
   captured at; one found stale and not retaken stays out of the release. A poster with a `from`
   (`user-docs/posters/shell.ts`) goes into the zip, and onto the site, with the first release that is not
   earlier than it: check that `from` is the version being cut. An rc comes before its release, so it leaves them out.
   A poster with `asOf` (`recital.ts`) has no screens to retake: read its cards against the docs its head names, redo its
   numbers and console frame, and move `asOf` and the dates in `foot`;
   not redone and no longer true, it comes out of `user-docs/posters/index.ts`.
6. **`pixi run bundle-check --build --launch`** — packs the bundle `release.yml` will pack,
   extracts it, imports both MCP servers from it, and boots the API server from it on `:8099`
   (~1 min, leaves the running app alone).
   Pass `--build`: without it the bundle carries whatever `frontend/dist` is already on disk, which
   is a build artefact unrelated to your working tree — before the v0.1.3 check it was five days and
   six merged UI PRs stale, and the check passed anyway, because no required path lives under
   `frontend/dist`. It costs almost nothing to be sure: `npm ci` is 2 s and the build 9 s, against
   ~40 s to pack the 288 MB tar and ~13 s to boot.

   The tar list is an allow-list, so a runtime directory nobody named is missing from the *stable*
   channel only, and the `dev` channel keeps working — which is how v0.1.1 shipped without `pluto/`
   and died at launch for every installer (#540). CI pins the same list, but this is the one that
   runs the thing. See `docs/SHIPPING.md` → *Building & releasing*.
7. **`julia scripts/publish_plugin.jl --all`** — push the example plugins to their own repos.
   `docs/examples/plugins/<name>/` is the SOURCE (CI loads and runs it, and a framework change lands
   with the example that uses it), while `github.com/schienstockd/<name>` is what a user installs.
   The two only converge when someone syncs them, and the first publications were done by hand:
   `ccia-importTracks` was 70 lines behind within days, so the version a user could install was
   missing every fix made to the version CI was testing. Run `--dry-run` first if you want to see
   what will move; "already up to date" is the common answer and costs nothing.

   The suite checks the structure (every example is in the registry, has a README, and its manifest
   points at its own repo) but NOT the drift — comparing against a published repo needs the network,
   so it belongs here rather than in CI.
8. Tag off `main` and push (`release.yml` builds + publishes; `pages.yml` then republishes the site from
   `main`, with the posters that waited for this release). Hyphenated tag = prerelease.
9. If it's a demo/onboarding/external build: verify the published artifact **installs clean** on a
   fresh machine + the target dataset before relying on it.
10. Only at a coarse boundary: add a MILESTONES entry (append-only).

### Regenerating the CHANGELOG section

The `CHANGELOG.md` `[Unreleased]` block is filled in *at release time* from the commit log, so it
never has to be maintained by hand between tags. Grab the one-liners since the last tag:

```sh
git log $(git describe --tags --abbrev=0)..HEAD --oneline --no-merges
```

Rename `## [Unreleased]` to `## [<version>] — <YYYY-MM-DD>`, drop the grouped notes under it
(Added / Changed / Fixed), add a fresh empty `## [Unreleased]` above it, and update the compare
links at the bottom of the file.

The CHANGELOG is no longer a *mirror* of the GitHub Release — it is the **source**. `release.yml`
runs `node scripts/changelogSection.mjs "$TAG"` and publishes what comes out, so the two cannot drift.
Check it renders before you tag:

```sh
node scripts/changelogSection.mjs v0.1.1        # exactly what the release (and the modal) will show
```

**Lead with what a user can act on wrongly.** A format change, a default that moved, a one-way door —
those go first, under *Read this first*. Write the line in `[Unreleased]` in the PR that changes it:
recital's changelog check (`python/cecelia/effectiveness/changelog_check.py`) warns when a task default
changes on a branch with no CHANGELOG line. Feature bullets can be discovered by using the app; a store
written in a format the previous version cannot read cannot.

**One line per bullet: what changed, and the PR number.** No measurements, no rationale, no "before,
X did Y" — that is in the PR and its commit, one click away. A read-first bullet adds the action ("re-run",
"re-crop") and nothing else. Don't take the previous section's length as the model: v0.2.11 ran to
1,700 words, and v0.2.12 was first drafted at 1,400 by copying it, then cut to ~450. Source the
bullets from PR *titles*, not bodies. `utils/changelogSection.test.ts` fails when a bullet in the
newest section or `[Unreleased]` is over 30 words, and when a bullet in the newest released section
has no PR number or an `Added` bullet no tier (`unmarkedBullets`).

## Overdue check

Being solo, it's easy to let the heartbeat slip. Rule of thumb: if it's been **> ~2 weeks since the
last tag and `main` has meaningful new commits**, you're overdue — cut one.

```sh
git describe --tags            # last tag
git log $(git describe --tags --abbrev=0)..HEAD --oneline | wc -l   # commits since
```
