# Workflow

*Local setup, GocciaScript change steps, verification, and what follows a merge, for every contributor.*

## Executive Summary

- **Local setup** — Install Lefthook for pre-commit formatting, then `lefthook install`
- **Change workflow** — Git and pull request mechanics follow known-good-route `git-workflow`; a GocciaScript change adds spec verification, tests, and docs or ADR updates
- **Pull request titles** — Conventional Commits, because `cliff.toml` builds the changelog from the squash-merge subject
- **Verification** — Run the JavaScript suite before every push: `lwpt build testrunner` and `./build/GocciaTestRunner -P tests`, after `bash fixtures/ffi/build.sh` in a new checkout ([Testing requirements](../../CONTRIBUTING.md#3-testing-requirements) explains `-P`)
- **After a merge** — `main` is delivered without a further step: CI runs on it, docs changes go live on the website, and a later nightly prerelease, built from a passing `main` commit that contains the merge, carries the programs ([After a merge](#after-a-merge)); `git-workflow`'s clean-up removes a merged worktree that holds only generated files ([Merged worktrees](#merged-worktrees))

## Local setup

After cloning, install [Lefthook](https://github.com/evilmartians/lefthook) so `lwpt format` runs on pre-commit:

```bash
# macOS
brew install lefthook

# Linux (Snap)
sudo snap install lefthook

# Linux (APT — Debian/Ubuntu)
# See https://github.com/evilmartians/lefthook/blob/master/docs/install.md
curl -1sLf 'https://dl.cloudsmith.io/public/evilmartians/lefthook/setup.deb.sh' | sudo -E bash
sudo apt install lefthook

# Windows (Scoop)
scoop install lefthook

# Windows (Chocolatey)
choco install lefthook

# Any platform with Go installed
go install github.com/evilmartians/lefthook@latest

# Any platform with npm
npm install -g lefthook
```

Register hooks once per clone:

```bash
lefthook install
```

Formatting, editor integration, and CI behavior are covered in [Tooling](tooling.md).

## Feature workflow

Branching, commits, pushes, and pull requests follow known-good-route
[`git-workflow`](https://github.com/frostney/known-good-route/tree/main/git-workflow). A GocciaScript change also needs:

1. **Implementation** that follows [Implementation principles](../../CONTRIBUTING.md#implementation-principles), [Critical rules](../../CONTRIBUTING.md#critical-rules), [Code style](code-style.md), and the architecture docs for the area you touch.
2. **Spec verification and annotation.** For ECMAScript behavior, verify semantics against the current official ECMA-262 text, then add `// ESYYYY` spec comments as described in [ECMAScript spec annotations](code-style.md#ecmascript-spec-annotations).
3. **Tests.** JavaScript tests under `tests/` are primary. A `scripts/test-cli-*.ts` check covers the command-line tools' behavior, such as the error a malformed source must fail with, which a JavaScript test cannot express. Add a Pascal `*.Test.pas` only for an internal that neither can reach. See [testing.md](../testing.md).
4. **Documentation** per [CONTRIBUTING: Documentation](../../CONTRIBUTING.md#documentation). Record a new architectural or design decision as an ADR under [`docs/adr/`](../adr/).

## Issues and pull requests

Pull request titles are Conventional Commits ([`git-workflow` § Merge](https://github.com/frostney/known-good-route/blob/main/git-workflow/SKILL.md#merge)):
`cliff.toml` builds the changelog from the squash-merge subject.

### Code review scope

CodeRabbit reads `.coderabbit.config.ts`, which inherits the central
`frostney/coderabbit` settings and the web-UI settings and skips the vendored
Agent Skills. Every skill listed in `skills-lock.json` is installed from
upstream by the skills CLI and refreshed by
`.github/workflows/update-project-skills.yml`, so findings on it belong upstream. A
skill under `.agents/skills/` that the lock does not list is project-authored
and is reviewed like any other file. The config reads the lock through
`skills-lock.yaml`, a symlink, because CodeRabbit's config sandbox imports
`.yaml` but not `.json`.

`.github/delivery/review-automations.json` tells the `address-feedback` and
`delivery-wait` helpers which evidence shows CodeRabbit finished reviewing the
exact head: its `CodeRabbit` commit status and its reviews, excluding skipped,
paused, and rate-limited notices.

### Stacked pull requests

A stacked pull request targets the layer below it rather than `main`, so
CodeRabbit, which reviews only pull requests based on the default branch, skips
it. Request each layer's review through `/address-feedback`, whose CodeRabbit
adapter owns the trigger and the exact-head completion check; its
[stack reference](https://github.com/frostney/known-good-route/blob/main/address-feedback/references/stack.md)
owns when a review round ends.

The PR workflow itself runs for every pull request whatever its base. Every
stacked branch also needs a [full CI](#full-ci) run before it is marked ready.

## Verify changes

```bash
lwpt build testrunner
bash fixtures/ffi/build.sh  # once in a new checkout: the library the FFI tests load
./build/GocciaTestRunner -P tests
```

[Testing requirements](../../CONTRIBUTING.md#3-testing-requirements) explains `-P`
and the one-time `--trust` alternative.

When you change a unit that a `*.Test.pas` program tests, also run the Pascal unit tests as described under [Run Pascal Unit Tests](../testing.md#run-pascal-unit-tests).

### Full CI

The PR workflow builds and tests on ubuntu-latest x64, where its `wasm` job
also tests the WebAssembly build. Its `win32-link` job cross-compiles the
production programs for `i386-win32` to check their
[SafeSEH inputs](win32-safeseh.md) and its `win32-tests` job runs that target's
Pascal tests, with `pr.yml`'s own compiler settings,
and runs none of them. The Engine workflow runs the JavaScript suite on the
other platforms. Full CI (`ci.yml`,
six targets including Windows, macOS and AArch64) runs only on [most merges to `main`](../build-system.md#which-merges-start-ci-and-engine), tags,
and manual dispatch. Run `gh workflow run ci.yml --ref <branch>` for every
stacked branch and for any platform-sensitive change: file-system paths,
processes, sockets or TLS, FFI, time zones, `Int64`/`Double` conversion, `Int64` loop counters or lengths
(32-bit `i386-win32`), byte layout (see
[Tooling: Platform-Specific Pitfalls](tooling.md#platform-specific-pitfalls)),
any `{$IFDEF}` platform branch, a change to `ci.yml`'s build settings, or a new or changed `scripts/test-cli*.ts` check
that compares a program's output text or a path it reports. Windows ends lines
with CRLF, and macOS reports temp directories under `/private/var` while
`os.tmpdir()` gives `/var`; until the shared harness helpers handle both
([#1595](https://github.com/frostney/GocciaScript/issues/1595)), only full CI
catches these.

A change to a prelude file (`source/engine/prelude/`), or to anything else the
engine allocates before a script starts, needs the run too. It can move the
[heap's accounting](../garbage-collector.md#memory-ceiling) by a few bytes,
and the `--max-memory` checks of `scripts/test-cli.ts` run their programs at
fixed limits, where those bytes decide at which step a refusal lands,
differently on each platform. The pull
request's `cli` job runs on x86_64-linux only, so a check that then fails on
another platform turns `main` red after the merge
([#2617](https://github.com/frostney/GocciaScript/issues/2617),
[#2956](https://github.com/frostney/GocciaScript/issues/2956)).

Dispatch it once, on the head that will merge: after the review rounds' fixes
are pushed. Its macOS jobs wait for runners the whole account shares, five at
a time, and a run on an earlier head has to be repeated once review fixes
land. On a stack, the run is part of each layer's required CI: dispatch every
layer at once when the stack is pushed after its last review round, before any
is marked ready, so no layer freezes before its own run passes. When a run
fails, fix the failure on that branch and dispatch again for the new head. A
frozen layer above it cannot take the changed base, so the stack is then
blocked rather than routed to a fix layer, whose run would leave the failed
layer's own run failed; the
[stack reference](https://github.com/frostney/known-good-route/blob/main/address-feedback/references/stack.md)
owns what happens next. A dispatched run's checks do not appear on the pull
request, and it belongs to the commit it started from, so check the run for
the branch's current head SHA rather than the newest run. The Engine workflow
(`engine.yml`) can be dispatched the same way; the engine guide's
[Gate](../engine/README.md#gate) says what it runs and which runs cancel which.

### Adding an engine test

The Engine workflow's tests, except test262, stand in `scripts/engine/ci`, not in
`.github/workflows/engine.yml`. You can also run them by hand on your own
machine, with `bash scripts/engine/ci/engine.sh` on Linux x86-64. A pull request
that changes a test runs only the jobs that read the test's script, where a
change to `engine.yml` runs every job of `pr.yml` and `engine.yml`. Change
`engine.yml` only for the jobs themselves, such as their runners, toolchain or
artifacts.

| Script | Job | Runs on |
|---|---|---|
| `suite.sh` | `suite` | Linux x86-64, with GocciaTestRunner |
| `engine.sh` | `engine` | Linux x86-64, with the engine's programs built; most tests belong here |
| `platform-build.sh` | `platform-build` | The runner that builds for one of the other five targets |
| `platform-library.sh` | `platform-test` | That target's own runner, for C programs that use the shared library |
| `platform-test.sh` | `platform-test` | That target's own runner |

A test is one block, at the place where it has to run:

```bash
step "What holds when it passes" <<'STEP'
scripts/engine/unit-fpc.sh engine \
  -obuild/some-test scripts/engine/some-test.pas
timeout 60 build/some-test
STEP
```

Its commands run in a bash of their own and stop at the first that fails. The
error names the test, and the tests after it are left out, except those with
`--always`. `scripts/engine/ci/step.sh` describes the options.

Run a script whose last line is `ok` when it passes with
`scripts/engine/ci/prints-ok.sh <command>…`, which prints the output and also
fails when the command exits with anything but 0, such as after a crash at the
end of the run.

When you run a script by hand, `step.sh` sets the variables it would get from
GitHub's runner. Give a platform script the target of the machine it runs on:
for another one, `platform-build.sh` also needs `FPC_TARGET_CPU` and
`FPC_TARGET_OS` ([Cross-compiling](../build-system.md#cross-compiling)), and
without them it tests the machine's own programs.

To run a test on the other targets too, add its program to the list in
`platform-build.sh`, which builds `build/<name>-test` (`.exe` on Windows), and
run it in `platform-test.sh`: the job hands over every `build/*-test*`,
without its executable bit, so start with `chmod +x build/<name>-test*`. macOS
has no `timeout`, so the tests there use `perl -e 'alarm …'`. `$ENGINE_TARGET`
names the target. List the files the new commands of `suite.sh` and the
platform scripts read in
[`.github/job-plan.yml`](../build-system.md#which-jobs-a-pull-request-runs);
`engine` already reads all of `scripts/engine`.

### Bun in the workflows

Workflows install the latest Bun release: use `setup-bun` without a
`bun-version`. When a new release breaks a check, fix the check. Johannes,
23 Dec 2026: "the point is we should have the latest Bun version".

## After a merge

A squash merge to `main` is delivered in up to three places without a further
step. Delivery is complete when each place that applies to the change has a
build that contains the merged commit; a merge that changes nothing the
website or the nightly carries is delivered once CI passes.

- **CI on `main`**, for every merge. The push starts `docs.yml`, and, unless
  the merge changes only the website or documentation, `ci.yml` and
  `engine.yml` ([which merges start them](../build-system.md#which-merges-start-ci-and-engine)).
  `gh run list --branch main --commit <full sha>` lists the runs, and each has
  to end in `success`. A merge that started only `docs.yml` needs no other
  run, unless it repairs a failed one: then start that workflow by hand with
  `gh workflow run <file> --ref main`. A newer push that starts them cancels the runs of an
  older `main` commit (`ci.yml` through its `supersede` job,
  [Build System](../build-system.md#ciyml--push-to-main--tags); `engine.yml`
  through its concurrency group, [Gate](../engine/README.md#gate)), so a
  cancelled run says nothing about the merge: read the runs of the next commit
  on `main` whose runs completed, which contains it. A run that failed is
  handled under `git-workflow`'s
  [default-branch health](https://github.com/frostney/known-good-route/blob/main/git-workflow/SKILL.md#default-branch-health).
  A push that changes a workflow file also starts `Nightly`, whose `keep` job
  only makes a branch and publishes nothing. Without the branch, the nightly
  passes over the commits with those workflow files once `main` changes them
  again. So rerun a `keep` that failed while `main` still has them; after that
  GitHub refuses the branch, unless another branch has the files.
- **The website**, for a change to one of the `site_paths` in
  `website/scripts/vercel-ignore.sh`, such as anything under `docs/` or
  `website/`. [gocciascript.dev](https://www.gocciascript.dev) publishes
  `README.md` and `docs/` as its documentation, so a merged docs change goes
  live. Vercel builds a `main` commit for production when a file in
  `site_paths` changed since its base commit
  ([which commits are built](../../website/README.md#which-commits-are-built)), or a
  [release is missing from the site](../../website/README.md#releases-reach-the-site),
  and otherwise skips it. The commit's newest `Vercel` status says which:
  `gh api repos/frostney/GocciaScript/commits/<sha>/statuses --jq 'map(select(.context=="Vercel"))[0].description'`
  prints `Vercel is deploying your app` while the build runs, `Deployment has
  completed` once it is live, `Canceled by Ignored Build Step` for a skipped
  commit, and a line that starts with `Deployment has failed` for a broken
  build, after which the site stays on the last build that completed. A later
  build of `main` that completes contains the merge as well. A page's address
  joins its path under `docs/` with `-`, a directory's `README.md` is the
  directory, and the root `README.md` is `/docs/overview`: this page is
  `/docs/contributing-workflow`, and `docs/adr/README.md` is `/docs/adr`.
  A page other than an ADR has its
  [place in the menu](../../website/README.md#the-docs-menu) by hand.
- **The nightly prerelease**, for a change to what its archives carry: the
  programs and the shared library built from `source/`, `tests/`, `fixtures/`, `benchmarks/`, `examples/`, and
  the licences (`LICENSE` and `packaging/THIRD-PARTY-LICENSES.txt`).
  `nightly.yml` republishes the `nightly` release from a `main` commit whose
  `ci.yml` run passed, for its push or started by hand on `main`;
  [Build System](../build-system.md#ciyml--push-to-main--tags) says which
  commit it takes, when it publishes nothing and what a manual run does.
  `gh release view nightly --json body --jq .body` names the commit the
  release was built from, which has to be the merge or a later commit on
  `main`. GitHub delays and skips the scheduled runs, so a nightly can trail a
  merge by many hours. The native archives hold the programs directly under
  `source/app`, and the `wasm32-wasip1` archive two of them as WebAssembly
  modules. No release ships the engine's own command-line host
  (`build/engine/goccia`), so for a change to it delivery ends with
  `engine.yml`'s run on `main`.

  To try a nightly by hand, run its test runner on the suite it ships, from
  inside the unpacked macOS or Linux archive for your machine: the archive
  carries the `fixtures/` the tests read and the FFI fixture library built for
  its platform
  ([#2874](https://github.com/frostney/GocciaScript/issues/2874)).

  ```bash
  cd gocciascript-nightly-<platform>
  ./GocciaTestRunner -P tests
  ```

### Merged worktrees

A worktree whose pull request is merged holds no work, only its checkout and
what a build left in it. `git-workflow`'s clean-up script
(`merged_worktrees.py`) removes such a worktree after a merge, and keeps one
that holds an ignored file it cannot tell from local data, because removing a
worktree deletes its ignored files too
([what is safe to remove](https://github.com/frostney/known-good-route/blob/main/git-workflow/references/merged-worktrees.md#safe-to-remove)).

`.github/merged-worktrees.json` names the ignored paths a build of this
repository writes again, beyond the dependency and build output the clean-up
knows by itself, such as `node_modules/`, `build/` and `website/.next/`:

| Path | Written again by |
|---|---|
| `fixtures/ffi/libfixture.dylib`, `.so`, `.dll`, `fixtures/ffi/.link/` | `fixtures/ffi/build.sh` |
| `.lwpt/sessions/`, `.lwpt/workers/`, `.lwpt/install.lock` | `lwpt` |
| `website/.source/` | `fumadocs-mdx`, in the site's `postinstall` |
| `website/src/generated/` | `ensure-generated-manifest.ts` in the site's `postinstall`, `fetch-binaries.ts` in its `prebuild` ([Playground engines](../../website/README.md#playground-engines)), `build-examples.ts` in its `postinstall`, `dev`, `build`, `test` and `typecheck` ([The examples](../../website/README.md#the-examples)), and `build-docs-search.ts` in its `dev` and `build` ([The docs search](../../website/README.md#the-docs-search)) |
| `website/vendor/`, `website/public/engines/` | `fetch-binaries.ts` in the site's `prebuild` ([Playground engines](../../website/README.md#playground-engines)) |
| `website/public/examples/` | `build-examples.ts`, as above |

A change that adds an ignored path a build or a script writes adds it to that
file. A path that can hold something a person asked for or put there stays
out: `tmp/`, where commands write the results and probes they were asked for,
`.lwpt/edits/`, where `lwpt patch` keeps a dependency someone is editing,
`.lwpt/tmp/`, where an interrupted `lwpt install` leaves the copies it restores,
`.lwpt/session-roots`, which names session directories outside the worktree that
only `lwpt repair` run here cleans up,
and `.goccia/`, the package cache of provider imports, which no build writes.
`website/vendor/` is listed whole although an offline build
(`SKIP_VENDOR_FETCH=1`) uses engines placed there by hand: the clean-up removes
them with the worktree, so keep the only copy of such an engine somewhere else.
The clean-up itself keeps a worktree for an `.env` or key file, inside a listed
directory too. It reads the file at the worktree's own `HEAD`, so a branch made
before a path was listed is still kept for it.
