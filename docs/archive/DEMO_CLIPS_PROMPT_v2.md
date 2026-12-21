> **ARCHIVED — not authoritative, do not act on this.** A frozen record of what was asked at the
> time. It is not a description of how the code works now, and not instructions to re-run. Second
> brief for [`docs/todo/DEMO_CLIPS_PLAN.md`](../todo/DEMO_CLIPS_PLAN.md); the first is
> [`DEMO_CLIPS_PROMPT.md`](DEMO_CLIPS_PROMPT.md) (#3151), whose plan merged as #3155.
>
> **Outcome (as of archiving, 2026-12-20):** not run yet. Since it was written, #3156 shipped the
> D1 site wording (gates "are not flagged yet") and the Open Graph tags, so "site clips only once D1
> is fixed" and the Stage 3 "Open Graph metadata" item are already met; the gate stamp D1 deferred
> is still unbuilt. The "nearly 100 findings" figure for the console post is dated: recount at
> drafting time.

# DEMO_CLIPS_PROMPT (revision: transparency, working blog, site)

## Purpose

Revise `docs/todo/DEMO_CLIPS_PLAN.md`. Cecelia already works in the open: the record, the claim checks, the AI disclosure, the audit report, "not yet independently tested". This plan adds a **working blog on Bluesky (`@cecelia-imaging`)**, where the maintainer documents building Cecelia with agents and using agents on real microscopy data, including what goes wrong. It is a diary, not an advertising channel. The GitHub.io site is the reference, not a funnel. Testers are an outcome. Named testers are asked directly, as a separate quiet track.

Bio (decided): "Building Cecelia, a cell-cell interaction analyser, with AI agents. Also using agents on our own microscopy data. Notes as I go."

## Read first

- The dress rehearsal of the clips came out **scripted** (second-by-second shot lists, timed captions, staged beats). Replace it.
- The earlier plan read like a campaign (post calendar, tester targets, everything funnelled to the landing page). Remove that.
- The plan had grown into too much infrastructure. **Stage the work** (below), and do not build the supporting pages before we know what readers care about.
- **Keep everything already verified:** code ratings and citations, decisions D1 to D4, the ffmpeg commands, site wiring, install and AI-off facts, the privacy check. Do not redo the audit. Mark each change.

## Principles

- **Real events, not staged mess.** Post what actually happened. Never prompt Claude to make a mistake or stage a failure.
- **Point at evidence** (a PR, the findings log, a judge report, the record), not at the landing page.
- **Capture first, decide later.** Record real sessions with an intent, not a script. Retake only when the UI is outdated or a bug hides the point.
- **Honest by default:** real durations, marked cuts, no unmarked speed-ups, wrong turns kept, no agent result presented as a biological finding.
- **Captions come after.** Analysis posts answer: `What Claude did / What I decided / What I checked / Still unverified`.
- **Voice:** first person, plain, terse. No hype, taglines or "what works / what breaks" triplets. Numbers are dated and sourced from the repo, findings log or judge output. No posting schedule.
- Add an **epistemic status line** (what this account is, what is not verified) to the pinned post.

## Prior art (seed list: open and read each, do not trust these summaries)

- Andrew Connell, "What broke: AI coding agent mistakes and the lessons I learned": https://www.andrewconnell.com/articles/ai-coding-agent-mistakes-lessons-learned/
- LessWrong, "Failure modes of Claude Code in a supervised but code-blind...": https://www.lesswrong.com/posts/RjuZ4spL96rtvbmLt/failure-modes-of-claude-code-in-a-supervised-but-code-blind
- Codeminer42, "My First Two Weeks as an Agentic Engineer": https://blog.codeminer42.com/my-first-two-weeks-as-an-agentic-engineer/
- HackerNoon, "I Used AI Coding Tools for 30 Days": https://hackernoon.com/i-used-ai-coding-tools-for-30-days-heres-what-made-me-faster-and-what-didnt
- Dynatrace, "10 things I learned writing 49,000 words about vibe coding": https://www.dynatrace.com/news/blog/10-things-i-learned-writing-49000-words-about-vibe-coding
- Anthropic, "Long-running Claude for scientific computing" (company post): https://www.anthropic.com/research/long-running-claude
- OpenAI, "Scientific computing in the age of agentic AI" (company post): https://openai.com/index/scientific-computing-agentic-ai/
- Simon Willison's blog: https://simonwillison.net

To check: most are one-off retrospectives, not running diaries; most cover web apps; none found cover microscopy or image analysis; the better ones name a failure and the guardrail it produced.

## Stages

**Stage 1: start now, no new infrastructure.** A pinned post with an epistemic status line. A screenshot post of the recital console with real dated numbers (nearly 100 agent-logged findings in a few days). The D1 post: the AI-written site overclaimed, and the check against the code caught it. A capture habit. The privacy check.

**Stage 2: as events and footage arrive.** Capture briefs for the four clips. Posts about a mechanism that made extra work, a guardrail doing its job, a miss, a slow or wrong analysis turn with the correction, and a question to the community. Site clips only once D1 is fixed.

**Stage 3: only if readers show interest.** Publishing a sanitised findings log or judge summary, a "how this is built and checked" page, a script that drafts posts from repo state, and Open Graph metadata. Propose these with a cost estimate and a trigger for each. Do not plan them in detail yet.

## Tasks

### 0. Prior art: do your own research
Open and read the seed items. Search for more, using web search and fetch if you have them: running dev logs of agentic coding (not only retrospectives), scientists and research software developers writing about agent-built tools, anything in bioimage analysis, microscopy or bioinformatics, and Bluesky accounts that do this. If you cannot search Bluesky, say so and give the maintainer search terms and hashtags to check by hand. Never invent accounts, names, posts or reception. Report only what you opened, mark what you could not verify, and say where you found nothing. Note format, how failures and numbers are shown, how privacy and security are handled, and visible reception. End with what to borrow, what to avoid, and what gap this blog could fill. Under about 60 lines.

### 1. Failure-mode mining (before drafting any post)
Find out what actually goes wrong in this project, so the posts come from evidence, not guesses.

Sources, mined locally:
- The findings log and recital reviewer output
- The weekly judge output and decide queue, including what the maintainer overturned
- PR descriptions, review comments and commit messages (fix-after-review commits, reverts, corrections)
- GitHub issues, as the bugs that got past the checks
- Claude Code transcripts (usually under `~/.claude/projects`, check where they are stored here): places where the maintainer corrected, stopped or redirected an agent, or an agent gave up
- The sessions console and worktree history (abandoned branches, pruned worktrees)

Method:
- Fix a time window and state it (for example, since a named date or release). Count within that window.
- Group failures into recurring patterns, for example overclaiming, silent assumptions, fixing the symptom, tests that do not test, scope creep. Let the patterns come from the data. Do not start from this list.
- Count rather than pick favourites. Include the boring, frequent failures, not only the dramatic ones.
- Separate what the checks caught from what they missed. The misses are the most valuable material.
- Find the guardrails that were added after a failure, and link each to the failure that caused it.
- Classification is done by an agent, so it will be tidy and confident. List 10 randomly chosen classified items for the maintainer to check by hand, and report how many you were unsure about.

Output: a "Failure patterns" table in the plan with: pattern, count, how it was caught, how many were missed, 2 to 3 evidence links (PR, issue, commit, finding id), the guardrail added, story strength, and publishable or hold. Rank the patterns. The post candidates in tasks 3 and 5 must come from this ranking.

Constraints:
- Do not copy transcript text into the plan. Cite the file and line or session id, and describe in one sentence. Any excerpt that might be published must pass the privacy check in task 6.
- Tag any finding that describes an unfixed vulnerability as "hold" and keep it out of the draft posts.
- Mark counts that come from sampling as approximate and unverified.

### 2. Material that already exists
Audit the repo for what can be shown, with paths, PRs or commits: the recital console and its findings (counts opened, closed, open now), the weekly judge and decide queue, the nightly fixer and requirements pipeline, the sessions console, the pre-push hook, the D1 catch, the #2294 reservations, the 403 refusal on an edited gate, the synthetic audit report, the direction map. Include effort and cost (time per review, PRs per week, share of the week on triage) and where a checking mechanism was noisy or made extra work.

### 3. Stage 1 posts
Using the ranking from task 1 where it applies, draft the pinned post (with the epistemic status line), the console post and the D1 post, in the plain voice, with the evidence each links to.

### 4. Capture briefs (replace the scripted clip cards)
For each planned clip (cluster populations, gate with a correction, segment-again staleness, the Workbench reserve): intent in one line, start state, what to watch for and keep (the wait, wrong turns), what counts as a usable take, and where the footage could be used. No timed caption tables and no scripted beats. Site clips may be lightly edited and must say so. Blog posts stay close to raw.

### 5. Stage 2 and 3 proposals
Propose 6 to 8 further posts across dev and analysis, taken from the ranked failure patterns in task 1 and the material in task 2, each with format, draft, evidence link and a closing question where natural. Then, for each Stage 3 item, give a cost estimate and the trigger that would justify building it. Include the low-effort capture habit (always-on recording or the OBS replay buffer, a fixed folder) and the budget of about 15 minutes per post.

### 6. Privacy and safety
- No home path, username, hostname, project uid, session id, token, `CLAUDE_CONFIG_DIR`, org, account or enterprise config
- No other sessions, prompts, memory or CLAUDE.md contents the maintainer would not publish
- No lab data beyond the cleared Fig. 1 projects. Say what "our microscopy data" in the bio allows us to show.
- **Security findings:** hold any finding that describes an unfixed vulnerability until it is fixed. Say how to tell them apart in the findings log.
- Redact by blurring or cropping only the sensitive fields. Do not tidy the rest.
- Check clips frame by frame and zoom into screenshots

### 7. Risks and measures
Risks: overexposure, being read as proof the method works, stale numbers, reflecting badly on a collaborator or tool, the blog crowding out real work, transparency inviting scrutiny before D1 is fixed. Measures: not follower counts or tester targets. Note replies from people describing their own setup, what the maintainer learns from them, and testers who arrive on their own.

## Output

- The revised `docs/todo/DEMO_CLIPS_PLAN.md`, with changes marked and D1 to D4 kept, including a short "Prior art" section
- Include the "Failure patterns" table from task 1
- Cite file paths, PRs and commits for repo claims and links for prior-art claims
- Mark each uncertain claim "unverified"
- Under about 350 lines
