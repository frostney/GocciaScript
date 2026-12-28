# The PR benchmark comparison builds main at the commit the PR is merged into

**Date:** 2026-12-28
**Area:** `ci`, `benchmarking`
**Issue:** [#3765](https://github.com/frostney/GocciaScript/issues/3765)
**Related:** refines [ADR 0076](0076-same-runner-benchmark-comparison.md), which builds `main` at `github.event.pull_request.base.sha`

## Context

A pull request's workflow run checks out a merge commit that GitHub makes: the
pull request's head merged into the base branch. The PR side of the benchmark
comparison builds that commit. The `main` side built
`github.event.pull_request.base.sha`, which can be an older commit of `main`.
What `main` gained between the two was then measured as the pull request's.

In 35 pull request runs of 27 and 28 December 2026 that built both sides, the
two sides held different commits of `main` in 8, by one to seven commits. In one
of them, #3731, a parser change, was marked 8 to 14% slower on three array
benchmarks. #3717, which only the PR side held, had slowed them. The runs, the
code layouts and the noise floor do not catch this, since the difference is
real.

## Decision

Every job that builds or names `main` for the comparison takes the first parent
of the merge commit, `$GITHUB_SHA^1`: `build-main`, `benchmark-layouts` and the
baseline commit in the JetStream report. In a merge commit GitHub makes, the
first parent is the base branch and the second the pull request's head. The two
builds therefore differ by the pull request alone.

The jobs check out the merge commit with its history and then its first parent,
since `actions/checkout` takes no `<commit>^1` as its `ref`. A checkout without
the parents fails the job rather than building another commit.

The `plan` job keeps `base.sha`. It lists the files between the merge base with
the head and the head. A newer `main` moves that merge base only when the branch
has merged a `main` newer than `base.sha`. The list then also holds what `main`
changed in between, so the job normally plans more jobs than needed, not fewer.
In all 35 runs both commits gave the same list.

## Consequences

- A run that is repeated compares the same two commits, since GitHub gives it the
  same `GITHUB_SHA`, even when `main` has moved since.
- In a stacked pull request, `main` in the comparison is the branch below it, as
  before.
- A change that slows a micro-benchmark shows on the pull request that makes it
  and no longer on others. No run on `main` compares the micro-benchmarks'
  timings.
