# A pull request runs only the CI jobs that read a file it changed

**Date:** 2026-12-23
**Area:** `ci`
**Issue:** [#3191](https://github.com/frostney/GocciaScript/issues/3191)
**Related:** [ADR 0243](0243-pr-benchmark-runs-measure-other-code-layouts.md)

## Context

A pull request ran every job of `pr.yml` and `engine.yml`, whatever it changed. A change to one Markdown file ran 64 jobs, 4 of them on macOS and 2 on Windows.

Only `win32-link` asked what changed, through a step of its own. It still started a runner to find out.

The last 100 merged pull requests ran 19,050 job-minutes on their final heads. 31 of them changed nothing that most of those jobs read: docs, the site, skills, pins and CLI tests.

## Decision

**Each workflow starts with a `plan` job.** On a pull request it lists the files changed from the merge base of the base and head commits to the head. It then skips every job that reads none of them. Every other job needs `plan` and asks its `skip` list in its `if:`.

**What each job reads is written once, in [`.github/job-plan.yml`](../../.github/job-plan.yml).** A job's `reads` flow to every job that needs it, and a job that runs takes every job it needs with it. [`.github/scripts/job-plan.ts`](../../.github/scripts/job-plan.ts) plans from that file with git and Bun alone, with no third-party action.

**The plan errs towards running.** A change to the two workflows or to what they use under `.github/` runs every job. So does any path the plan does not know.

When git cannot list the files, every job runs. When the plan job fails, the jobs that need it are skipped and the run fails.

**The plan is checked against the workflows on every run.** The `plan` job fails when they disagree, before it plans anything.

**Every other event runs every job.** That covers pushes to `main` and dispatched runs. `ci.yml` is unchanged.

## Consequences

- A docs-only or website-only pull request runs `plan`, `docs` and `website`, and no macOS or Windows job.
- An engine change runs every job but `website`. Every pull request waits about 10 seconds for `plan` before its first job starts.
- Over the last 100 merged pull requests, the plan would have skipped 1,159 of 6,400 jobs, 16.4% of the job-minutes.
- A job that starts to read a new kind of file needs its entry changed. A path that no entry names runs every job until one does.
- A skipped comment job keeps the pull request's earlier comment, which can describe an earlier head.
- `timing-comment` needs `benchmark`, so a change that runs `test` runs the benchmark jobs too.
