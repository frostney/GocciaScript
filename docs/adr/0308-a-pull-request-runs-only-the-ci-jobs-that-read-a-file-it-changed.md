# A pull request runs only the CI jobs that read a file it changed

**Date:** 2026-12-23
**Area:** `ci`
**Issue:** [#3191](https://github.com/frostney/GocciaScript/issues/3191)
**Related:** [ADR 0243](0243-pr-benchmark-runs-measure-other-code-layouts.md)

## Context

A pull request ran every job of `pr.yml` and `engine.yml`, whatever it changed. A change to one Markdown file ran 64 jobs, 4 of them on macOS and 2 on Windows.

Only `win32-link` asked what changed, through a step of its own. It still started a runner to find out.

The last 100 merged pull requests ran 19,050 job-minutes on their final heads. With the plan below, 33 of them skip at least one job, and 22 skip half the jobs or more: docs, the site, skills, pins and CLI tests.

## Decision

**Each workflow starts with a `plan` job.** On a pull request it lists the files changed from the merge base of the base and head commits to the head. It then skips every job that reads none of them. Every other job needs `plan` and asks its `skip` list in its `if:`.

**What each job reads is written once, in [`.github/job-plan.yml`](../../.github/job-plan.yml).** A job's `reads` flow to every job that needs it, and a job that runs takes every job it needs with it. [`.github/scripts/job-plan.ts`](../../.github/scripts/job-plan.ts) plans from that file with git and Bun alone, with no third-party paths-filter action.

**The plan errs towards running.** A change to the two workflows, to `.github/actions/` or `.github/scripts/`, to the plan, to `.gitattributes` or to a `.gitignore` runs every job. So does any path the plan does not know.

When git cannot list the files, every job runs. When the plan job fails on a pull request, the jobs that need it are skipped and the run fails.

**The plan is checked against the workflows on every run.** The `plan` job runs the planner's own tests and that check before it plans anything. The check also holds the `plan` job to the commits it is given, since a wrong one would compare a commit with itself and skip every job. On a pull request a failure fails the run; on any other event it warns and every job runs.

**Every other event runs every job.** That covers pushes to `main` and dispatched runs. `ci.yml` is unchanged.

## Consequences

- A docs-only or website-only pull request runs `plan`, `docs` and `website`, and no macOS or Windows job. A change to the playground's runner in the site runs `wasm` too.
- A change under `source/` runs every job but `website`, which runs too when the change touches the fetch sources the site's tests hold to the engine. Every pull request waits about 10 seconds for `plan` before its first job starts.
- Over the last 100 merged pull requests, the plan would have skipped 1,283 of 6,400 jobs, 18.3% of the job-minutes.
- A job that starts to read a new kind of file needs its entry changed. A path that no entry names runs every job until one does.
- A skipped comment job keeps the pull request's earlier comment, which can describe an earlier head.
- `timing-comment` needs `benchmark`, so a change that runs `test` runs the benchmark jobs too.
