# A merge that changes only the website or documentation starts no engine builds or tests

**Date:** 2026-12-29
**Area:** `ci`
**Related:** refines [ADR 0308](0308-a-pull-request-runs-only-the-ci-jobs-that-read-a-file-it-changed.md)

## Context

ADR 0308 made a pull request run only the jobs that read a file it changed, and kept every push to `main` running every job. So a merge that changed one web page built the engine for every platform again, on macOS runners too, which are the scarcest.

It did harm as well as cost. A newer push to `main` cancels the `ci.yml` and `engine.yml` runs of the merges before it, so a page merge ended the engine tests of the engine merge before it.

Of the 415 merges between 15 and 29 December 2026, 26 changed only the website or documentation.

## Decision

**Such a merge starts no run of `ci.yml` or `engine.yml`.** Both filter their pushes with the same `on.push.paths`: everything but `website/`, `docs/` and Markdown. Markdown under `tests/` and `fixtures/` still counts, because it belongs to the suite and the archives.

No run is better than a run whose jobs are all skipped. That one would still cancel the run before it, and it would succeed without builds, so the nightly would take its commit and find nothing to publish.

**The documentation checks have a workflow of their own, `docs.yml`.** It runs on Linux for every push to `main` and every tag, and `ci.yml` no longer has them.

**No file under those paths is an exception.** `engine.yml`'s `engine` job compiles the programs in `docs/embedding.md` and `docs/late-modules.md`, and `ci.yml` publishes its reports with scripts under `website/`. A pull request that changes one of the two guides already runs `engine`, and one that changes the scripts runs the site's tests. The next engine merge reads them again.

**`job-plan.ts check` fails when the two lists differ.** It runs in the `plan` job of every pull request.

## Consequences

- An engine merge's tests are no longer cancelled by a page merge that follows it. Another engine merge still cancels them.
- The newest commit on `main` can have no `ci.yml` run. The nightly passes over such a commit to the newest one that passed.
- A page merge that repairs a red `ci.yml` or `engine.yml` run does not start the run that shows it. Someone starts that one by hand.
- A failed documentation check on `main` no longer fails `ci.yml`, so it no longer holds back the nightly.
- Tags still run everything, since GitHub does not filter pushes of tags by path. So do runs started by hand.
- GitHub reads only the first files of a very large diff (300 or 3,000, depending on its version). An engine merge that large whose first files are all pages would start no run, and has to be started by hand.
