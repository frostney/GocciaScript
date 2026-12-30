# GocciaScript builds, tests and ships as an lwpt package

**Date:** 2026-12-25
**Area:** `build`, `tooling`, `embedding`
**Related:** [#826](https://github.com/frostney/GocciaScript/issues/826), [Embedding](../embedding.md),
[Build System](../build-system.md),
[lwpt ADR-0011](https://github.com/frostney/lwpt/blob/main/docs/adr/0011-build-lifecycle-hooks.md),
[lwpt ADR-0017](https://github.com/frostney/lwpt/blob/main/docs/adr/0017-packages-lwpt-canonical.md)

## Context

GocciaScript's first goal is to be embedded, but a Pascal project cannot depend on it the way it depends on a
library. The engine only compiles after `build.pas` has generated includes for it, so each project that embeds it has
to fetch the source, run that step and set the search paths itself.

[lwpt](https://github.com/frostney/lwpt) is the package manager and build tool of the sister projects. It installs a
dependency from its repository at a release tag and puts its source on the compiler's search paths. It also builds,
tests and formats a project from one manifest. lwpt's ADR-0017 names GocciaScript as the first project to adopt it in
full, and makes lwpt's packages the maintained source of the units both projects have: command line, testing, HTTP
client, semver and TOML. Since then both sides have changed their copies.

GocciaScript has 2,266 lines in `build.pas` and a formatter of its own that do what lwpt does for every project. A
trial build of the bare loader with lwpt showed that lwpt compiled every unit again after each edit, for reasons in
lwpt that can be fixed there.

## Decision

**The repository is the package.** It has one `lwpt.toml` at its root, and a project that embeds the engine depends on
`frostney/GocciaScript` and compiles it from source. There is no separate package or binary release for embedders.

**lwpt is the only toolchain.** `lwpt build`, `lwpt test` and `lwpt format` replace `build.pas` and `format.pas`, which
are deleted. What lwpt lacks is added to lwpt, not worked around here. The switch is one pull request, merged once
every program and test gives the same result both ways on every platform CI covers.

**Everything the engine needs to compile is committed.** The prelude includes go into `source/generated` beside the
locale, Unicode and time zone data, written by a script that CI checks, together with an empty prelude snapshot and the
version include. The release pull request sets the version in both `lwpt.toml` and that include, as lwpt's own does. A
project that compiles the engine from source gets that version, with the commit and the build date as `unknown`.
GocciaScript's own builds keep today's values: a prebuild script writes an include with the version from git, the commit
and the date, which is read before the committed one.

**The prelude snapshot is made by a prebuild script.** lwpt runs only the root project's scripts, so that a dependency
cannot run code during a build (lwpt's ADR-0011). The script compiles the program for the machine it runs on, runs it
once to record the compiled preludes, and writes them as an include in the project. A project that wants the fast start
adds two entries to its own `lwpt.toml`: the script, and that include's directory, which has to come before the empty
snapshot on the include path.

**lwpt's packages replace GocciaScript's copies** of the semver, command line, testing and HTTP client units. The last
three first get what GocciaScript's copies have. **The TOML parser stays**: it builds the engine's own data tree, with
Temporal values, which lwpt's package does not.

**Shared units that stay are named `Goccia.<Unit>`,** and `Shared.inc` is folded into `Goccia.inc`. Pascal unit names
must be unique in a program, and lwpt's packages bring their own `StringBuffer`, `FileUtils` and `Shared.inc`. They stay
in `source/shared`.

This departs from lwpt's ADR-0017 in two points: that record also has GocciaScript's TOML parser replaced, and its other
shared units moved into packages of their own under `packages/`.

**GocciaScript moves to lwpt 1.0.** The fixes and package changes it needs go into that release.

Considered and not taken:

- **Only the packages, with `build.pas` kept.** It would have to learn to install packages and find their units, and two
  build tools would describe the same programs.
- **A committed snapshot in the package.** Each program loads different preludes, and an embedder can add its own, so
  no single snapshot fits, and one alone is a 17 MB include.
- **Generating the prelude includes on the embedder's side.** Every embedding project would need the entries for it
  before the engine compiles at all.

## Consequences

- A project depends on GocciaScript with one line in its `lwpt.toml`. The first release it can depend on is the first
  one after the switch.
- Without the snapshot, creating an engine compiles its preludes. In a trial on a busy Mac each new engine took 70 to
  140 ms that way, and 2 to 5 ms with the snapshot.
- A change to a prelude also changes its committed include, and CI fails when the two do not match.
- lwpt compiles test programs on the platform that runs them. CI cross-compiles the ones for arm64 Linux and Windows on
  x86-64 Linux today.
- The shared units change their names, so a program that uses one by name has to follow.
- Fixes to the command line, testing, HTTP client and semver code are made in lwpt.
