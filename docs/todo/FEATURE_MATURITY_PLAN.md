# Feature maturity — tiers on the guides, badges, report

**Status:** **P1 + P2 built** (2026-11-02); P3 open. Decisions 1–9 agreed in discussion; starting tiers
seeded from `FEATURE_MATURITY_TIERS.md` — the 7 Tested proposals are seeded as Beta with a "maintainer
review → Tested" item, pending the maintainer's review of each fails-if line.

**Related:**
- Parent: [`HARDENING_AUDIT_PLAN.md`](HARDENING_AUDIT_PLAN.md) — the depth scores and gaps that fill
  the graduation checklists; [`HARDENING_SURFACES.md`](HARDENING_SURFACES.md) — the surface inventory
  (which tasks have no guide); [`HARDENING_RESULT_CORRECTNESS.md`](HARDENING_RESULT_CORRECTNESS.md) —
  per-feature gaps and the test evidence that exists.
- Data gaps: [`CALL_FOR_DATASETS_PLAN.md`](CALL_FOR_DATASETS_PLAN.md) — `frontend/src/lib/callForDatasets.ts`.
- Guides: `frontend/src/lib/guides/` (`types.ts` → `GuideDef`, `mapData.ts` → `MAP`), the page map
  (joins in `utils/guideMap.ts`, no longer drawn in the app since 2026-11-14), its checks in
  `utils/guideMap.test.ts`, and `user-docs/README.md` generated from the same data.
- Pill extended: `components/ComingSoonBadge.vue` ("the ONE way to signal an incomplete surface").
- Release checklist: [`../RELEASING.md`](../RELEASING.md).
- Starting tiers: [`FEATURE_MATURITY_TIERS.md`](FEATURE_MATURITY_TIERS.md) — 58 features, provisional, with the maintainer's
  decisions of 2026-11-02.

## Goal

Know where we're at, and let a user see it too: how mature each feature is, what it has been tested
on, what would move it up, and what data would help. And see where guides are missing — either
because nobody wrote one, or because the feature isn't there yet. Users often work around a problem
instead of reporting it; seeing that a feature is early makes "should I report this?" easier, and the
report should cost one click.

Precedent: spacr labels every feature Stable/Beta/Alpha in a table.

## Decisions (agreed 2026-11-02)

1. **Badge, never hide.** Early features stay reachable; no opt-in toggle.
2. **The scale below, with Stable reserved and unused.** Each tier names the evidence it takes, not
   how it feels.
3. **Tiers live on the guides.** A guide teaches one feature, so the guide carries that feature's
   tier. The Guides dialog's map becomes the maturity overview; no new header modal.
4. **A feature with no guide is listed, not invisible.** It gets a tier too and shows on the map as
   "no guide yet". That list is the gap list: either write the guide, or the feature isn't ready.
5. **Every feature has an explicit tier.** No silent default; a test fails on an untiered page or task.
6. **Only the maintainer promotes.** A tier changes only by editing the registry, in a
   PR that carries the evidence; the maintainer merges it. An agent may open that PR and argue for it, never promote.
7. **Demotion on a confirmed wrong-result bug.** A Tested feature with a confirmed wrong-result bug
   drops to Beta in the fix PR, until a test guarding that bug lands.
8. **Promotion happens in the PR, and is swept at the release cut** — not in the weekly judge.
9. **Features with no scientific result are exempt** (blackboard, Movies, Tasks, tour, profiles): a tier
   says how far to trust a result, and these produce none. No badge, no maturity row.
10. **On the map, a dot per tier with a legend, not a pill.** A pill on every page button was clutter
   (nearly every page is Beta); an unexplained dot, or marking only Experimental, said nothing. One
   `.cc-dot` tone per tier, a legend line under the grid (2026-11-02, from the maintainer's look at P1).
11. **Test sets go through the call for datasets** — one registry, a `kind: 'build' | 'test'` field;
   the modal shows "Help us build" then "Help us test" (`CALL_FOR_DATASETS_PLAN.md`, Decision 9). Every
   record with `needs` carries a `datasetAsk`, or a `noAsk` reason when the need isn't data (an HPC
   site); `maturity.test.ts` enforces it.

## The scale

| Tier | Meaning | What the user should do | Requires |
|---|---|---|---|
| Coming soon | Not usable yet | Nothing; it's a placeholder | Nothing |
| Experimental | Runs, but not checked on realistic data. May be wrong; may change between patches | Check every result by hand | An explicit entry |
| Beta | Works on real data, and someone has checked the results by hand | Spot-check results. Result changes are announced in the CHANGELOG | `testedOn` filled in honestly; who checked and when; a dataset ask linked if there is a known data gap |
| Tested | An automated test fails when the result is wrong | Use it normally. Result changes are announced in the CHANGELOG | A result-checking test, its path recorded as evidence |
| Stable | *Reserved, unused.* Provenance recorded, upgrades safe | Rely on it across versions | Audit level 4: outputs record what produced them, and saved work migrates |

- **Breadth is not level.** `testedOn` ("intravital 2-photon, one lab") is separate from the tier.
  Outside users and other data widen `testedOn`; they don't gate a tier. Requiring another person's
  feedback for Tested would leave the tier empty until there are outside users.
- **No re-run promise yet.** "Result changes come with a re-run note" needs enforcement (the deferred
  recital check in `HARDENING_AUDIT_PLAN.md`); until then the promise is only the CHANGELOG line.
- **Today gating and cluster assignment are both Beta.** The difference shows in `testedOn` and
  `needs` (cluster assignment needs multiplex data). Gating is the first candidate for Tested.

## Proposed shape

- **`GuideDef` gains a `maturity` record:**
  `{ tier, testedOn, checkedBy?, evidence?, next?, needs?, datasetAsk? }`.
  - `checkedBy` — who checked results by hand, at which version, on which data (image or dataset
    id). Beta's human attestation can't be tested and goes stale as code changes, so the map shows its
    age and the release-cut sweep lists old ones. "Code changed since" needs a feature → code-path
    map, which is deferred; until then age is the signal.
  - `evidence` — per claim: test file + testset/test name, and a "fails if…" line saying what wrong
    result the test would catch, so whoever promotes can judge it (Tested).
  - `next` — the graduation checklist: 1–3 items, each open or done. Filled from the hardening
    audit's per-feature gaps, not from opinion; refreshed when the matrix is re-scored.
  - `datasetAsk` — the call-for-datasets entry id.
- **Features with no guide** get the same record in one list beside the guides (e.g.
  `lib/guides/unguided.ts`), keyed by page route or task.
- **Tests.** `guideMap.test.ts` already proves every sidebar page has a map entry. It extends to:
  - every page and every registered task is taught by a guide or listed as unguided, with a tier;
  - every Tested feature's `evidence` paths and test names exist and are not marked skipped or broken
    (`@test_skip`/`@test_broken`, `skip`/`xfail`, `it.skip`), so deleting or disabling the evidence
    fails CI until the tier drops or the evidence is fixed. A test that skips only when a fixture file
    is absent is fine — the fixture is committed;
  - every `datasetAsk` id exists in `callForDatasets.ts`.
- **The map shows it, one expandable row per feature.** Collapsed: the badge. Expanded: tested on,
  evidence, the "to reach the next tier" checklist, and "needs data" with the call-for-datasets link —
  for users that reads as "your data could help here". Unguided features show as a dimmed "no guide
  yet" row. `user-docs/README.md` gets the tier column for free.
- **Coming soon stays on the flags that already carry it** — the task JSON `comingSoon` /
  `comingSoonNote` (`frontend/src/tasks/types.ts`, read in `utils/taskGating.ts`) and the nav item
  `soon` (`lib/navGroups.ts`, rendered in `AppSidebar.vue`). The map derives Coming soon from them; a
  `maturity` record covers Experimental and up, and the test fails on a feature that is both flagged
  `comingSoon` and given a tier. One source per fact.
- **Tiers on the existing pill.** `ComingSoonBadge` gains a `tier` prop; "Coming soon" is the bottom
  of the same scale.
- **The tier's dot in every page header and beside the picked task**, opening that feature's map row —
  the map's dot, word in the tooltip, every tier (Beta included, so nothing unmarked reads as "fine").
  First built as a word badge for Experimental / Coming soon and a `pi-signal` glyph for the rest; the
  glyph read as a network indicator and the two looks differed page vs task, so one dot (2026-11-07,
  maintainer). The map shows every tier.
- **"Something wrong?"** next to each badge and on each map row: opens a prefilled GitHub issue with
  feature, tier, version, OS and the last task name. Task params only on an explicit tick — GitHub is
  public and params carry paths and project names. The URL builder lives in `lib/links.ts`, next to `recipeRequestUrl` and `CECELIA_NEW_ISSUE_URL`.

## Promotion and demotion

- **In the PR.** The PR that ticks the last `next` item also proposes the tier change in the registry.
  The discussion happens there; merging is the maintainer's decision.
- **At the release cut.** A step in `docs/RELEASING.md`: list features whose `next` checklist is
  complete but tier unchanged, and confirmed wrong-result bugs in Tested features since the last tag.
  Also list Beta attestations older than N releases. `scripts/maturity_sweep.mjs` computes the list
  (*Hand checks* below); the maintainer signs off. The CHANGELOG carries the tier lines at the same time.
- **Not the weekly judge.** It runs unattended and fixes; promotion is the maintainer's call and rare. Later, if a
  demotion slips past a release cut: the judge may flag "confirmed wrong-result bug in a Tested
  feature" as an issue. It never changes a tier.

## Hand checks

Promotion used to wait on two things nobody kept up: a checklist ticked by hand (tests landed and the
items stayed open), and a `checkedBy` recalled after the fact (16 of 17 Beta records had none at the
v0.2.14 cut). Both are now recorded when they happen, and the release sweep reads them.

- **A checklist item names its test** (`byTest(text, path, test, done)`, `NextItem.test`). The
  maturity test fails while `done` disagrees with whether that test exists and is not skipped, so the
  PR that lands the test ticks the item. Name the test when you write the item. An item with no test
  (a hand check, a fixture ask) is still ticked by hand.
- **A hand check is a stamp on the run that was checked.** Preferences → *Record hand checks* (off by
  default, a profile setting) shows **Looks right** on a module page's result line. It stamps a `done`
  run of that function on the image open in the viewer with `handChecked = {by, at}`
  (`set_hand_check!`, `POST /api/images/handcheck`); the run already records its version, project and
  image. With one output of the function on the image it is one click on its newest run; with several
  (`handCheckRuns`: the newest run per output) the click opens a list of them by output name and date,
  and the user picks the one they looked at — the viewer has no single "output on screen" to follow.
  Clicking again withdraws it. A user's stamp stays in their project and never changes a tier.
- **The sweep computes the table** (`node scripts/maturity_sweep.mjs <projects dir>… --cut <version>`,
  `utils/maturitySweep.ts`): per feature its tier, checklist met/total, the newest check (a run's
  stamp, else the record's `checkedBy`), and a suggestion — `→ Beta` (Experimental, checklist done,
  a check), `→ Tested?` (Beta, checklist done, evidence), `needs a hand check`, `no dated hand check`,
  `check is from <version>` (a Beta check more than `STALE_AFTER` = 3 releases old, counted over the
  git tags up to the release being cut, so a new minor is one step), `check has no version — stamp a
  run` (a record's hand-written `checkedBy` with no version: one stamped run replaces it, the sweep
  does not guess a version from the date), and `read #n first` / `read #n — demote?` (below). A record's `handCheck` (a pointer
  to a written check, no date) is not a dated check: it never fills the *Last hand check* column. The maintainer decides each
  row in the release PR; the promote writes the tier, `checkedBy` from the stamp, and a CHANGELOG line.
- **Beta needs a check; Tested needs tests.** Matching the scale: Beta = checked by hand on real data,
  Tested = a test fails when the result is wrong — so `→ Tested?` is offered on the checklist and
  evidence alone, with or without a check; the *Last hand check* column shows whether there is one.

- **Reports since a check.** A "Something wrong?" report (`problemReportUrl`) carries a
  `Feature: <title> (<tier>)` line in its body; the sweep reads those issues through `gh`
  (`reportFeature`) and lists, per feature, the ones still open or made after its last check (compared
  as instants: a stamp's time is local, GitHub's UTC). The title is matched as it was when the report
  was filed, so a report on a since-renamed feature names no row: the runner lists those under the
  table (`unmatchedReports`) rather than dropping them. Any comes before a promotion: `read #n
  first` on Experimental and Beta, `read #n — demote?` on Tested and Stable. Not every report is a wrong
  result, so it is a list to read, not a demotion. A bug filed by hand without that line, or a fix
  whose commit names no feature, is not counted: those stay the release audit's read (*Promotion and
  demotion* above).

## Example — gating (Beta → Tested)

Evidence that exists today (read 2026-11-02): gate membership against known answers incl. a logicle
gate selecting by raw value (`app/test/suite/gating.jl` → "Gates"), logicle golden values vs
FlowUtils ("Transforms"), a real-fixture gate matching an independent count
(`app/test/suite/pop_df.jl` → "pop_df integration (KDIeEm)"). `next`:
- ☐ Compare channel names when copying gates or pooling across images; refuse or warn on mismatch
  (`popmanager/copy.jl` checks column presence only — hardening gap 2).
- ☐ A test that copies a gate onto a fixture with swapped channels and asserts it does not silently
  select the wrong marker.

Not checked: whether nested populations have a real-data test that a child is a subset of its parent.

## Gating goes through the loop first

Before the registry is built, gating's two `next` items land in their own PR (channel-name check on
copy/pool + the swapped-channel test), and this plan's gating example records them as evidence. That
tests the process end to end on one real feature; P1 then seeds gating as Tested with that PR as its
evidence, and the registry shape is informed by a real case.

## Phases

- **P1** — **built.** `maturity` on every guide + the unguided list + the tests; expandable rows on the map;
  tiers in user-docs. Starting tiers drafted from the inventory and step 2, corrected by the maintainer, marked
  provisional until the matrix re-scores them. Where it landed:
  - Records: `lib/guides/maturityRecords.ts` (`GUIDE_MATURITY`, keyed by guide id; each guide reads its
    own) and `lib/guides/unguided.ts` (`UNGUIDED`); the type is `Maturity` in `lib/guides/types.ts`. A
    record's `covers` lists the task fun_names / routes it tiers beyond the guide's own run and page; a
    composite's steps are covered through the composite. `handCheck` points at a written hand-check
    (PROVENANCE.md and co.) where there is no dated `checkedBy`.
  - Logic + checks: `utils/maturity.ts` / `maturity.test.ts` — every page and every task JSON under
    `app/src/tasks/` tiered exactly once; flagged Coming soon never tiered; every evidence path and test
    name exists (all tiers), none skipped or broken for Tested; every `datasetAsk` exists; copy budgets.
  - Map: the page buttons carry the badge; a Maturity section (`components/MaturityMap.vue`) lists every
    non-exempt feature by group, expandable; Coming soon rows derive from the task flags. Guide rows in
    the picker carry the badge. Words of the scale: `lib/guides/tiers.ts`.
  - user-docs: a Maturity column in the sidebar tables.
  - **Moved 2026-11-14:** the page map left the Guides dialog, and the Maturity section became its own
    dialog (`components/MaturityDialog.vue`, open flag `lib/maturityOpen.ts`, legend on top), reached from
    every maturity dot and Help ▾ → Feature maturity (WORKFLOW_RECIPES_PLAN → *The dialog's first view*).
- **P2** — **built.** Badges on pages and the task picker; "Something wrong?" link. Where it landed:
  - Pages: `components/MaturityIndicator.vue` in the app HEADER, following the route — pages have no shared
    header (ModuleLayout, ModulePage and the pipeline pages each draw their own), so one mount covers
    every page. Every tier: `ComingSoonBadge tier dot` (the tier dot alone; the tooltip names it) —
    replaced a `pi-signal` icon for Beta and up, which read as a network indicator. It opens the Feature maturity dialog on that
    feature's row (`openMaturityRow`, `lib/maturityOpen.ts`). Exempt pages show nothing (no row to open).
  - Task picker: TaskRunner's `<option>` gets `· Experimental` (text only in a native select); the picked
    task gets the same `MaturityIndicator` as the header (its tier dot + report button). Coming soon tasks already read "— Coming soon" and can't be
    picked. The Chains palette is not badged.
  - "Something wrong?": `components/ReportProblemButton.vue`, a popover → `problemReportUrl`
    (`lib/links.ts`) on the bug form: feature, tier, page, version, OS (the server's pixi platform), last
    task name + status. **Params: an explicit per-report toggle in the popover**, never remembered.
  - Logic + tests: `pageMaturity` / `taskMaturity` / `taskOptionSuffix` in
    `utils/maturity.ts` (every page and task link lands on a map row); `lib/links.test.ts`.
- **P3** — the release-cut step in `RELEASING.md`; CHANGELOG entries carry the tier.

## Deferred

- Prompts at task end/failure in early areas, and local friction counting (re-runs with changed
  params, cancels, repeated errors). Worth it once badges and the report link are in use.
- The weekly judge flagging demotions (see above).
- Recital check on tiers (from the hardening brief) — flag-only at most; see `HARDENING_AUDIT_PLAN.md`.

## Open questions

- Starting tiers — drafted in [`FEATURE_MATURITY_TIERS.md`](FEATURE_MATURITY_TIERS.md); 7 proposed for
  Tested pending the maintainer's review of each fails-if line; cluster assignment needs their PROVENANCE.md line.
- A guide that spans several features (a recipe, or segment → measure): tier the feature it is named
  for; a recipe shows each step's badge.
