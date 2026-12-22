# Confined config outputs and sandbox paths refuse malformed and unspellable paths

**Date:** 2026-12-21
**Area:** `cli`, `permissions`, `sandbox`
**Related:** [ADR 0099](0099-canonical-utf16-text-boundaries.md),
[ADR 0122](0122-unified-capability-model.md),
[ADR 0262](0262-a-library-or-base-config-is-opened-only-by-the-utf-8-bytes-that-were-judged.md),
[ADR 0265](0265-write-back-skips-a-name-the-locale-cannot-spell-instead-of-writing.md),
[ADR 0268](0268-copy-in-reads-a-host-name-as-its-utf-8-bytes-in-every-locale.md),
[ADR 0280](0280-process-text-is-utf-8-in-every-locale.md),
[Build System](../build-system.md#configuration-file-gocciajson),
[Permissions](../permissions.md#config-files),
[#2851](https://github.com/frostney/GocciaScript/issues/2851)

## Context

[ADR 0262](0262-a-library-or-base-config-is-opened-only-by-the-utf-8-bytes-that-were-judged.md)
left config `log` and `sandbox.copy-rw` paths as follow-up work (#2851), and
the scope notes on #2851 expanded that check to every key
`ConfineConfigOutputPaths` confines (`log`, `audit-log`, `coverage-output`,
`profile-output`, `source-map`, `output`) and every config `sandbox` path
(`copy`, `copy-rw`, `diff-file`). After
[ADR 0280](0280-process-text-is-utf-8-in-every-locale.md) made process text
UTF-8 in every locale, three gaps remained:

1. A lone UTF-16 surrogate in a config output path or `sandbox.diff-file` was
   converted to `U+FFFD` during `StringReplace` or `TStringList` path splitting
   before `openat(2)`, so `./pwn-\uD800.log` and
   `./.\uD800./outside/pwn.json` created files with `U+FFFD` in their names
   instead of failing.
2. `GocciaBundler` opened its `.gbc` output directly with `TFileStream.Create`
   and checked directory targets with `DirectoryExists`, bypassing
   `CreateHostOutputStream` and converting paths through the file-system code
   page: under `LC_ALL=C`, `./out-\u00e9.gbc` overwrote `out-?.gbc` and
   `./\u00e9` wrote inside an existing `?/` directory.
3. Confined output paths and `sandbox.diff-file` did not check whether the
   resolved path survived the locale's file-system code page before opening.

Unlike `FFI.open` and `extends` ([ADR 0262](0262-a-library-or-base-config-is-opened-only-by-the-utf-8-bytes-that-were-judged.md)),
whose RTL calls send single-byte locale bytes directly to the host,
`HostOutputFiles` and `ReplaceHostFileBeneath` open files by their UTF-8 bytes
via `openat(2)` on POSIX. Even so, RTL path helpers and fallbacks (such as
`DirectoryExists` or `TFileStream.Create`) and console diagnostics still
convert through `DefaultFileSystemCodePage`, where unspellable characters
become `?`. Using the code-page round-trip check (`HostPathSurvivesCodePage`,
[ADR 0265](0265-write-back-skips-a-name-the-locale-cannot-spell-instead-of-writing.md))
prevents `?` aliasing under `LC_ALL=C` and keeps confined outputs consistent
with sandbox write-back without refusing Latin-1 or Latin-9 names (such as
`café.log`) that those locales can spell.

## Decision

1. **Refuse embedded NULs and unpaired surrogates on the value as written and
   on the resolved path.** `ConfineConfigOutputPaths`,
   `Goccia.CLI.SandboxMode` (`sandbox.copy`, `sandbox.copy-rw`, `sandbox.diff-file`),
   `RegisterConfinedHostOutput`, and the shared `TrySplitRelativeHostPath`
   helper used by `ReplaceHostFileBeneath`, `TryHostDirectoryIdentityBeneath`,
   and `RemoveHostTreeBeneath` all require `HostPathIsWellFormed` before
   confinement, registration, or splitting can drop or replace a lone
   surrogate. Config path refusals raise `TParseError` (exit status 1).
2. **Use the code-page round-trip check for confined output paths and
   `sandbox.diff-file`.** `HostPathCodePageRefusal` in `FileUtils` checks
   `HostPathIsWellFormed` on the raw and resolved paths and
   `HostPathSurvivesCodePage` on the resolved path, matching
   [ADR 0265](0265-write-back-skips-a-name-the-locale-cannot-spell-instead-of-writing.md).
   Under `LC_ALL=C`, non-ASCII output paths are refused before running; under
   `ISO-8859-1` and `ISO-8859-15`, characters the locale spells keep working
   while characters outside the code page are refused; under UTF-8 and Windows,
   every well-formed path works. As in
   [ADR 0262](0262-a-library-or-base-config-is-opened-only-by-the-utf-8-bytes-that-were-judged.md),
   the check covers the full resolved path, directories above the config
   included.
3. **Keep `sandbox.copy-rw`'s existing UTF-8 copy-in and write-back split.**
   `sandbox.copy` and `sandbox.copy-rw` check `HostPathIsWellFormed` at config
   resolution and keep [ADR 0268](0268-copy-in-reads-a-host-name-as-its-utf-8-bytes-in-every-locale.md)'s
   UTF-8 lookup for copy-in and
   [ADR 0265](0265-write-back-skips-a-name-the-locale-cannot-spell-instead-of-writing.md)'s
   `HostPathSurvivesCodePage` refusal at write-back.
4. **Route `GocciaBundler` outputs through `CreateHostOutputStream`.**
   `GocciaBundler` opens `.gbc` outputs through `CreateHostOutputStream` and
   checks confined directory targets with `UTF8HostDirectoryExists`, bringing
   the bundler under the same pinned no-follow confinement as every other
   confined output writer.

## Consequences

- No confined config output or sandbox config path with an unpaired surrogate
  or embedded NUL can reach the host under a rewritten name (`..`, `U+FFFD`,
  or `?`), in any locale or on any platform.
- Under `LC_ALL=C`, accented confined output paths and `sandbox.diff-file`
  fail with status 1 before running rather than aliasing an existing `?` file
  or directory; Latin-1 and Latin-9 accented output paths keep working under
  those locales, and UTF-8 locales remain unaffected.
- `GocciaBundler` config `output` enforces the same pinned directory and
  single-link leaf guarantees (`HostOutputFiles`) as the other CLI tools.
- `Unicode2AnsiMove` and process-wide conversions remain unchanged.
