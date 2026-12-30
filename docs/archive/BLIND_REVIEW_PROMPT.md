> **ARCHIVED — not authoritative, do not act on this.** A frozen record of what was asked at the
> time. It is not a description of how the code works now, and not instructions to re-run. Current
> design lives in `docs/<AREA>.md` and `docs/todo/*_PLAN.md`.
>
> **Outcome:** not run as of archiving (2026-12-30, `origin/main` 98b1127d2).

# Blind pre-publication review of Cecelia

You are a sceptical referee for a Nature Protocols submission describing this software. You have not seen it before. Find the flaws that would get it rejected or embarrass the authors. Do not fix anything or edit source files.

## Ground rules
- Review the Julia version ("feijoa"). Flag legacy code or docs that could confuse a user about what to run.
- Treat CLAUDE.md, agent docs, plans and TODOs as the authors' claims, not as evidence.
- Every finding needs evidence: file and line, or command and output, or a source URL.
- Say what you could not verify. Never guess that something works.
- Explore from the README and paper claims, not only along paths the authors point you to. Check that stated parameters and thresholds match the code.
- This review will be run more than once. Work independently: do not read earlier review files.
- Findings are leads for a human to check. Mark each as confirmed by running, confirmed by reading, or suspected.
- Judgements on biology and statistics need a domain expert: list them separately as questions.

## Phase 1: research the bar (before reading the code)
Search the web, then write a short rubric with sources. Verify these leads and look for newer ones:
- Nature Protocols author and reviewer guidance, including code and software requirements
- Schmied et al. 2024, Nature Methods, checklists for publishing images and image analyses (doi:10.1038/s41592-023-01987-9); QUAREP-LiMi
- JOSS review checklist; pyOpenSci review guide; FAIR4RS principles
- ReproRepo (arXiv:2606.18237), LLM agents auditing repository reproducibility
- Author-in-the-loop agentic reproducibility audit at STAI-X 2026 (arXiv:2610.22465)
- Comparable tools in intravital and immunological image analysis (cell tracking, behaviour analysis, gating, spatial): what they offer, how they validate, how their papers were evidenced

Separate established standards from your own opinion. If no standard exists, say so.

## Phase 2: review the repo against the rubric
1. Install: follow the README literally on a clean machine. Record every undocumented step.
2. Worked example: is there data, and can a newcomer get from images to a result?
3. Claims: list each claim in README and docs; mark it backed, partly backed or unbacked.
4. Science: defaults, units, coordinate handling, statistics, unit of replication, silent failures.
5. Reproducibility: pinned dependencies, seeds, provenance, replay versus re-run.
6. Tests: do they check scientific correctness, or only that code runs?
7. Publication basics: licence (including dependencies), citation, versioned release, archived DOI, security and hard-coded paths.

Keep "did it run" apart from "is the result right": a successful run can still give wrong or incomplete output.

If you cannot run commands, do the static review and list what still needs running.

## Output: REVIEW.md
- Verdict: reject, major revision or minor revision, in three sentences
- Findings ranked blocker / major / minor: evidence, why it matters, smallest fix
- Gaps against comparable tools, kept apart from flaws
- Questions for a domain expert
- Not verified
- The five things to fix first
