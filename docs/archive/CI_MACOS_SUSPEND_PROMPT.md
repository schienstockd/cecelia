> **ARCHIVED — not authoritative, do not act on this.** A frozen record of what was asked at the
> time. It is not a description of how the code works now, and not instructions to re-run. What CI
> runs today is [`.github/workflows/ci.yml`](../../.github/workflows/ci.yml).
>
> **Outcome:** run 2026-12-26 on `origin/main` 9a85a2eda. `ci.yml` runs macOS nightly and on a manual
> run; the four `verify-*` workflows run it on a manual run only. Restoring it is
> [#3453](https://github.com/schienstockd/cecelia/issues/3453). Read against main:
>
> 1. The required checks are in the `Protect main` ruleset; there is no classic branch protection. The
>    three `macos-latest` contexts have to come out of it before the jobs leave PRs, or every PR waits
>    on checks that never report.
> 2. No job `needs:` a macOS job and there is no aggregate gate job.
> 3. Releases are not exposed: `release.yml` builds one OS-independent bundle on Ubuntu, so there is no
>    macOS release build to keep.

# Task: temporarily stop macOS CI from blocking PRs

Repo: `schienstockd/cecelia`

## Context
GitHub-hosted macOS runners often never get assigned, which stalls CI.
Reference: https://github.com/actions/runner-images/issues/15291
This is a temporary measure. Keep it small and easy to revert.

## Step 1: Investigate, then stop and report
- List every workflow and job using a macOS runner, including matrix entries, reusable workflows and release builds.
- List required status checks (branch protection and rulesets via `gh api`). Say if you lack access.
- Find jobs that `needs:` a macOS job, and any aggregate gate job.
- Check recent runs: how often do macOS jobs queue, time out or fail, and is it really runner acquisition rather than our code?
- Propose the exact diff and settings changes. Wait for approval.

## Step 2: Implement
- Remove macOS from PR and push checks. Linux and other checks stay unchanged.
- Run macOS nightly and on `workflow_dispatch`, with a `timeout-minutes` on the job. Note that this does not limit queue time.
- Do not rely on `continue-on-error`.
- Make sure no gate job or required check waits on a skipped or missing macOS job.
- Do not delete macOS-specific code or tests.
- Keep release builds for macOS. Flag them if the outage would block a release.

## Step 3: Hand over
- List the branch protection changes I need to make by hand, before merging.
- Open an issue to restore macOS checks, review date 2027-01-08, with the revert steps.
- Add a short comment in the workflow linking that issue.

## Restore when
Nightly macOS runs have been picked up reliably for 7 days in a row.

## Done when
A test PR goes green without waiting on macOS, and a manual macOS run can still be triggered.
