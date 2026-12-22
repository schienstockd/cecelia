<!--
Keep it short. Delete sections that don't apply. The checklist mirrors the
conventions in CLAUDE.md and docs/DEV.md — it's a reminder, not paperwork.
-->

## What & why

<!-- One or two sentences: what changes, and the problem it solves. -->

## Checklist

- [ ] Scoped to one logical change (branch off latest `main`, conventional prefix).
- [ ] Tests updated/added and passing (`pixi run test-pkg` / `test-api` / `test-frontend` / `test-py` / `test-mcp` as relevant).
- [ ] Docs updated (the per-area doc in `docs/`, and `CLAUDE.md` if a convention changed).
- [ ] **Discovery-first**: checked the matching `docs/inventory/*.md` + grepped before adding anything cross-cutting; reused the canonical helper rather than rolling a new one. Added a line to the area file if a new shared component was added.
- [ ] No analysis logic leaked into the API or frontend (it lives in `Cecelia.jl`); no new language added.
- [ ] GUI: a change a user sees (a `.vue` file, a style, any text they read) lists its shots; the contact sheet (`pixi run doc-sheet`) stays on your machine, never in the repo or a PR comment (lab data); otherwise "no visible change". Committed images go only in the folders `repo_images.py` lists (`docs/todo/PR_CAPTURES_PLAN.md`).
- [ ] AI-written? The body ends with the footer naming the model id + Claude Code version (agent PRs: the Bash guard prints the line).

## Notes / caveats

<!-- Known limitations, follow-ups, or anything a reviewer should scrutinise. -->
