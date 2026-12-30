# A Pascal host names the folder a script's imports may read

**Date:** 2026-12-25
**Area:** `embedding`, `host capabilities`
**Related:** refines [ADR 0122](0122-unified-capability-model.md); [ADR 0346](0346-a-module-load-follows-the-rules-of-whoever-asks-for-it.md), [#3508](https://github.com/frostney/GocciaScript/issues/3508), [#823](https://github.com/frostney/GocciaScript/issues/823)

## Context

ADR 0122 denies by default: without grants, nothing reaches outside the process but a literal import inside the project.
`TGocciaEngine` did not hold to that for module files. A host that set no `Capabilities` got no `fetch` and no `FFI`,
yet a script could import any file the process could read, at a path it computed as well. A host that did set them, even
to `TGocciaCapabilities.None`, got a project it had not named: the engine looked for a goccia config above the entry's
file name and otherwise took the entry's folder. That name is only a label in many hosts, so a run called `main.js`
could read modules from the working directory.

The command-line programs are different. Their user names a script file, and its project follows from that.

## Decision

**A script run by a Pascal host reads module files only where the host said it may.**

- `Capabilities` is `TGocciaCapabilities.None` until the host sets it, for module files as for everything else.
- The module-graph exemption applies inside `ProjectRoot`, and only when the host set it. The engine no longer looks for
  a project. Otherwise a `read` grant has to cover the file.
- A refusal is ADR 0122's `PermissionDenied`. When no project is set, its suggestion for a literal
  import names both settings and the file's folder.
- `DiscoverProjectRoot` stays public. It is how the command-line programs find the project, and they call it themselves.
- What a host supplies needs neither setting: native, provided and virtual modules, and the loads it makes to set the
  engine up between runs (ADR 0346). A sandbox's files are its own and are not judged.

## Considered options

- **Keep the discovered project as the default.** Rejected: the folder a script may read would still depend on a file
  name and on what happens to lie above it.
- **Refuse at `Run` when neither setting is made.** Rejected: most embedded scripts import no file, and such a host
  should need no setting.

## Consequences

- It breaks hosts whose scripts import files. A host adds one line, `Engine.ProjectRoot := DiscoverProjectRoot(FileName);`,
  for the project of an entry, or names a folder of its own.
- A host that fetches provider packages without a `ProviderGraph` check grants `read` for the folder they are installed
  in: without `Capabilities`, nothing judged their files before.
- The files a config names (ADR 0346) are judged in a host that set no `Capabilities` too. Files in the config's own
  tree need nothing.
- A host with an `AuditSink` and no `Capabilities` now gets the read policy's decisions too.
- The command-line programs behave as before.
