# Hidden paths cover every line a run prints, and only the command line or the root config turns them on

**Date:** 2026-12-01
**Area:** `errors`, `cli`
**Related:** [#2474](https://github.com/frostney/GocciaScript/issues/2474), refines
[ADR 0225](0225-hidden-paths-show-files-relative-to-the-config.md), [Errors — Hidden paths](../errors.md#hidden-paths)

## Context

[ADR 0225](0225-hidden-paths-show-files-relative-to-the-config.md) added `--hide-paths` for diagnostics' locations:
stack traces, the uncaught error's `-->` line, parse warnings and the JSON reports' file names. It kept error messages,
a permission error's `Suggestion:` line and the lines that echo an input (`Running script`, the test runner's progress
lines) as they were, and it let a nested config's `"hide-paths": false` turn the option off for its files. A run with
the option on still printed host directories, which is what the option exists to prevent. On 2026-12-01 Johannes
decided both points ("Agree with all"): those lines hide paths too, and only the root config or the command line sets
the option.

## Decision

- **Every line a run prints that names a host file shows it hidden**, in the form ADR 0225 set (relative to the root
  inside it, `<external>/<name>` outside it): error messages and warnings, a permission error's `Suggestion:` line
  (the path and the directory a grant would name), the lines that name an input or an output (`Running script`, the
  test runner's `[n/m]` lines, the bundler's `Compiling:` and `Compiled to`, `Source map written to`,
  `Path not found`) and the warnings about a config. The root itself, which a suggestion can name as a directory, is
  shown as `.`.
- **Where a path is mapped:** text the engine makes during a run (a suggestion, a message) maps it with
  `ShownHostPath` under the root the running engine sets for its thread, so an embedder's `DiagnosticPathRoot` hides
  it too. Text the CLI prints maps it with `TGocciaEngineOptions.ShownPath`.
- **The setting holds for the whole run.** `--hide-paths` and the root config's `"hide-paths": true` turn it on;
  `TGocciaEngineOptions.DiagnosticPathRoot` is `''` when it is off and every file of the run uses the same root. A
  nested config's `"hide-paths"` is ignored, with a warning when its value disagrees with the run's.
- **Unchanged:** what the program computes for itself (`import.meta.url`, `import.meta.resolve()`, relative imports,
  and an import specifier as the source wrote it, which a `PermissionDenied` message quotes and the code frame shows),
  the report files an operator asks for (audit log, coverage, profile output), the path stored in a `.gbc` header,
  sandbox mode, and the trust-management commands (`--trust` and the commands that list or remove trusts), whose
  output is the list of config paths the operator asked for.

## Consequences

- One host file has one spelling in a run's output with the option on: a message and a suggestion name it as its
  stack frame does.
- A suggestion's `--allow-read=<external>/...` cannot be pasted back as a flag; the option trades that convenience for
  not showing where the file is. Without `--hide-paths` the suggestion names the real path.
- A nested config can no longer turn the option off for a directory of test fixtures; run without `--hide-paths` to
  see their full paths.
- Output written before the root config is read (an error in reading the root config itself, `--config` naming a path
  that is not there) cannot know the setting and keeps the path as given.
