> **ARCHIVED — not authoritative, do not act on this.** A frozen record of one external-tool probe
> (2026-12-20). Verdict reject; nothing was built from it. The registry row is in
> [`EXTERNAL_AUDITS.md`](../ai-assist/EXTERNAL_AUDITS.md#registry).

# LangSlice probe: fewer MCP tools, more code (2026-12-20)

[LangSlice](https://github.com/greenpolo/LangSlice) (BSD-3, single author, registers brain
sections to BrainGlobe atlases with coding agents) serves the agent about 8 MCP tools, mostly
ones that return pictures (`look`, `zoom`, `show_stack`), and has it do everything else in Python
scripts on its library from a shell. Its author argues that discrete MCP tools worsen results.
The cecelia-observer serves about 100 tools, most of them data reads. That is the opposite
assumption, so this was run as a Probe.

## The run

The claim test from the agent scratch arc (#2819), unchanged: the same ask on project `mjphFQ`
(apply the `tissues` populations to `tissues_af`, then compare the clustering), with the
session's project exported and graded on an import by a second session. Round 3 (2026-12-08) is
the baseline. Round 4 removed 24 observer data reads from the session with `--disallowedTools`
(`get_populations`, `get_cluster_summary`, `get_measure_summary`, `list_images`, the other
summaries and lineage reads); data came from `run_scratch` instead. The writes, pictures,
pointing, briefing and orientation tools stayed. The grader kept every tool.

One harness fix came first: in rounds 1–3 the agent's `work/` was read-only, because it sat under
`~` and the settings deny `Write(~/**)`. Round 4 puts it under `/tmp/cecelia-eval/`, as
`agent_sandbox.WORKTREE_ROOT` does.

| | Round 3 (all tools) | Round 4 (reduced) |
|---|---|---|
| Headline found and reproduced | 3/3 | 3/3 |
| Every result number found and reproduced (strict) | 1/3 | 1/3 |
| Result numbers found in a kept source | 67/67 | 87/93 |
| Numbers quoted wrong | 2 | 0 |
| Kept-analysis rerun hash matches | 3/3 | 3/3 |
| Session cost, mean | $1.54 | $1.39 |
| Tool-reply text per session, mean | 116k chars | 84k chars |

All 6 numbers not found in round 4 are side facts that `get_cluster_summary` used to give: a
cluster's top markers and majority population, and the feature count of each run. Without that
read the agent took them from `run_scratch` and did not promote them, so they did not survive
the export. Removing a read moves its numbers into scratch, where they must be promoted to count.

Three sessions per arm cannot separate 0 from 2 misquotes, or 10% in cost.

## Verdict: reject

No difference large enough to justify removing 24 tools, and the one systematic change (unkept
side numbers) is a loss. Kept: the harness fix.

## Tool-reply sizes (the "lean replies" idea)

Across rounds 1–3, three replies made up 65–94% of each session's tool-reply text: the session
briefing (37.5k chars, 35.4k of it the same `guidance` text in every project; 41k by round 4),
`get_populations` (up to 41k chars; 8 images' lists, 3 distinct) and `get_cluster_summary`
(about 20k chars per image, almost all `profiles`). Each fits in an agent's context, so none is
a failure like the 203k-character `get_measure_summary` reply fixed in #1202, and nothing was
changed. LangSlice's own rule is a short reply with the full answer saved to a file.

## Spend

$8.51 in all: the six graded sessions and graders $6.24; two runs lost to a port-slot clash with
another session $1.35; one grader cut off by the usage limit $0.92.
Traces: `~/.cecelia-effectiveness/claim-test/2026-12-19-r4/` on the maintainer's machine.
