> **ARCHIVED — not authoritative, do not act on this.** A frozen record of what was asked at the
> time. It is not a description of how the code works now, and not instructions to re-run. Current
> design lives in [`docs/ai-assist/GOVERNANCE_INDEX.md`](../ai-assist/GOVERNANCE_INDEX.md) and the
> docs it lists.
>
> **Outcome:** not run. Reviewed 2026-12-01 together with `STRUCTURED_VS_FREE_AGENT_PROMPT.md`. The
> survey only pays off if the BIABench comparison runs, and that was dropped. The Part 5 scope question
> (which BIABench tasks Cecelia can attempt) was answered in the review: native for HeLa nucleus/cytoplasm,
> cell counting, BBBC014 NF-κB and 3D lateral line; partial for 6; none for the other 6 (spots,
> stitching, SMLM, H&E, DIC).

# AGENT_APPROACHES_AUDIT_PROMPT

Read-only research and design task. Do not change code. Output one document: `docs/todo/AGENT_APPROACHES_AUDIT.md`.

## Why

We want to test whether Cecelia's structured platform (typed tasks, MCP toolset, per-technology guides, QC measures, task history) makes an agent better at bioimage analysis than the same model driving a generic harness. BIABench is the candidate yardstick, and you are already reading its repo.

Before designing that test, learn how the other published agent systems are set up, so we know what the real differences are, what they got right, and what we should not repeat.

## Systems to examine

Biology/bioimage agents (BIABench tests several of these):
- Agentic-J (Fiji/ImageJ, containerized, human-in-the-loop, project record, reuses past successes)
- CopilotJ (Fiji/ImageJ, conversational multi-agent)
- Omega (napari, conversational)
- GenCellAgent (routes between Cellpose, micro-SAM and others)
- BioImage.IO Chatbot (model zoo)
- LSM-Copilot (skill-flow for fluorescence microscopy)
- Biomni (Python tool-use, action discovery) and STELLA

General coding harnesses used as baselines in BIABench: Claude Code, Codex, DeepSeek Harness.

Benchmarks and evaluation designs (compare how they score, not just what):
- BIABench (outcome score and process score, VLM judge, repeats)
- BixBench, BixBench3, BiomniBench, BioAgent Bench, BioML-bench, ReX-MLE, BioXArena, MicroVQA, AutoQC-Bench

Skip any you cannot reach. Say which.

## Ground rules

- Use primary sources: the paper, the repo, the docs. Cite each claim with a URL or file path.
- Mark every claim as **verified** (you read the source), **reported** (a secondary source says so) or **unknown**. Do not fill gaps with plausible guesses.
- Do not assume any system is good because it is published. Note when a result comes from the authors' own system.
- Facts already established from the BIABench paper, to be checked, not trusted:
  - Routine 2D tasks scored well, some 3D and time-axis tasks stayed below 0.25 for every agent.
  - Run-to-run variance exceeded the difference between agents.
  - Failing runs often claimed completion, and process score and runtime did not separate right from wrong.
  - Biology-specific agents did not beat general coding agents when run autonomously. The authors co-developed Agentic-J.
  - Detailed expert instructions redistributed scores more than they raised them.

## Part 1. How each setup differs

For each system, fill the same table row. Keep cells short and factual.

| Axis | Question |
|---|---|
| Interface | Code execution, GUI automation, MCP/tools, chat in a viewer? |
| Grounding | Curated domain knowledge, skills, guides, retrieval? Static or learned? |
| Structure | Free-form code, or typed tasks/steps with schemas? |
| State and memory | Project record, history, reuse of past successes, provenance? |
| Human role | Autonomous, human-in-the-loop, human approves steps? |
| Self-checking | QC measures, overlays, sanity checks, critic agents? Built in or left to the model? |
| Evidence output | What can a human inspect to verify a result independently of the agent's summary? |
| Reproducibility | Can the run be replayed? Parameters and versions recorded? |
| Failure handling | Retries, timeouts, detection of false completion? |

Then summarise in one paragraph per system: what is its central bet, and what does it give up for it?

## Part 2. How the benchmarks differ

For each benchmark compare:
- Task source and ground truth (real studies, synthetic, reconstructed)
- What the agent chooses (method and tools, or prescribed method)
- Scoring (deterministic metric, rubric, LLM judge) and how the judge was validated
- Repeats, and whether harness and model are varied separately
- What it cannot tell you

Pay particular attention to BIABench's process-score design and its finding that process score did not predict outcome. What would a better process measure look like?

## Part 3. What Cecelia has that these lack, and the reverse

Ground this in the actual Cecelia repo, not in our assumptions. For each Cecelia feature relevant to agent performance (MCP toolset, imaging-technology guides, task QC measures, task history and chain-from-history, population/gating co-driving, recital reviewers), state:
- Which axis from Part 1 it addresses
- Which other system comes closest
- Where Cecelia is weaker or absent (e.g. non-fluorescence modalities, 3D, anything BIABench exercises that Cecelia cannot do)

Be blunt about gaps. A structured platform may help on tasks it supports and be irrelevant or harmful on tasks it does not.

## Part 4. Testable hypotheses

Propose at most six hypotheses of the form "the structured platform improves X because Y", each with:
- The mechanism (which Part 1 axis)
- The measurable prediction (outcome score, run-to-run variance, false-completion rate, time to correct result)
- What result would refute it

Candidate directions to consider, not to adopt by default:
- Lower run-to-run variance from typed tasks and fixed tool contracts
- Fewer silent failures from built-in QC outputs
- Better time-lapse performance from tracking-specific tools and guides
- Guides help on dataset types they cover and hurt where the dataset breaks their assumptions

## Part 5. Experiment design on BIABench

1. Which of the 16 tasks can Cecelia's toolset attempt at all? Mark each: yes / partly / no, with the reason. Time-lapse and fluorescence tasks matter most.
2. How to wrap the Cecelia agent as a BIABench adapter (`run(instruction, input_dir, output_dir)`). List what the wrapper must do and what must not leak (ground truth, source-study retrieval).
3. Arms, holding the model fixed:
   - A: bare coding harness
   - B: harness plus Cecelia guides only
   - C: harness plus Cecelia MCP toolset
   - D: full platform
   State which comparisons isolate which effect, and what each confounds.
4. Repeats, budget, and the statistics needed given the reported run-to-run variance.
5. Additional measures beyond BIABench's scores: false-completion rate, whether the human-facing evidence was sufficient to catch a wrong result, and a hidden-ground-truth audit of the agent's preferred approach.
6. Risks to validity: tasks outside Cecelia's scope, our own familiarity with the platform, judge leniency, benchmark contamination.

## Output format

`docs/todo/AGENT_APPROACHES_AUDIT.md` with these sections: Summary (10 lines max), Part 1 table, Part 2 comparison, Part 3, Part 4, Part 5, Open questions, Sources. Lead with the findings that would change what we build or test. Do not pad.

## Stop conditions

Stop and report rather than guess if: a source is unreachable and the claim matters, the Cecelia repo contradicts an assumption above, or the experiment cannot be run without ground-truth leakage.
