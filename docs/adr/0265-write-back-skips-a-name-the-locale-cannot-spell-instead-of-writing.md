# Write-back skips a name the locale cannot spell instead of writing another one

**Date:** 2026-12-09
**Area:** `sandbox`, `permissions`, `cli`
**Related:** [ADR 0099](0099-canonical-utf16-text-boundaries.md),
[ADR 0119](0119-host-applied-sandbox-write-back.md),
[ADR 0262](0262-a-library-or-base-config-is-opened-only-by-the-utf-8-bytes-that-were-judged.md),
[Permissions — Write-back](../permissions.md#write-back),
[#2871](https://github.com/frostney/GocciaScript/issues/2871),
[#2837](https://github.com/frostney/GocciaScript/issues/2837),
[#2852](https://github.com/frostney/GocciaScript/issues/2852),
[#2883](https://github.com/frostney/GocciaScript/issues/2883),
[#2887](https://github.com/frostney/GocciaScript/issues/2887)

## Context

The sandbox's file system keyed its entries by the process code page: under `LC_ALL=C` every non-ASCII character of
a name became `?`, so `é.txt` and `ü.txt` were one file, and in every locale two names that differ only in an unpaired
surrogate were one file. #2871 makes a sandbox name the script's UTF-16 string in every locale, so the sandbox now
holds names the host's locale may not spell.

Write-back ([ADR 0119](0119-host-applied-sandbox-write-back.md)) sends those names to the host. The final open sends
a name's UTF-8 bytes ([ADR 0099](0099-canonical-utf16-text-boundaries.md)), but the path is split into its components
on the way through the process code page, so under `C` a sandbox `é.txt` reached the host as `?.txt`, and the report
counted it as written. Before #2871 the second of two such files had already replaced the first in the sandbox; after
it, both would be written to the one host file `?.txt`.

The issue leaves two answers open, with the choice belonging to #2837's question of what a host name means under a
locale that cannot spell it:

1. **Write the UTF-8 name.** Keep every component as UTF-16 up to the open, which sends UTF-8, so `é.txt` is written
   as the bytes C3 A9 under `C` too. The file has its right name. But the engine that wrote it cannot read it back
   under the same locale: `--copy tree` with that file ends with `Copy path could not be read: …/??.txt`, so the
   next run of the same command fails, and the report line that names the file prints `?` in its place.
2. **Skip and report.** Write a name only when it survives the process code page unchanged, and otherwise skip the
   file, name it with the reason, and fail the run.

A name with an unpaired surrogate has no UTF-8 form under either answer.

## Decision

The second. Before any conversion, `PlanWriteBack` checks each path below its input as the sandbox holds it:

- **Unpaired surrogate.** A name with one is skipped in every locale and on every platform, with
  `has an unpaired surrogate in its name, which no host file name spells, skipped`. Whether such a name may exist in
  the sandbox at all stays #2852's question; until it is answered the sandbox keeps it as its own entry.
- **Not in the code page.** A name the process code page cannot spell (`HostPathSurvivesCodePage` in `FileUtils`:
  well formed, and the same text after a round trip through the code page) is skipped with
  `has a character in its name that this locale's encoding cannot spell, skipped (run under a UTF-8 locale to write
  it back)`. Under `C` and `POSIX` that is any non-ASCII name; under ISO-8859-1 or ISO-8859-15, a character outside
  that code page.

Each such file counts as skipped in `write-back: N file(s) written, M skipped`, and the run exits 1, as a refused
link or a failed write does; other files are still written. A name that survives is written as its UTF-8 bytes, as
before. Write-back never writes a file under a name the locale's encoding changed, and never a `?` name. The check is
the round trip and not
[ADR 0262](0262-a-library-or-base-config-is-opened-only-by-the-utf-8-bytes-that-were-judged.md)'s byte comparison,
because nothing judges a write-back name by its bytes: the name written is the sandbox's own, and the round trip is
exactly the condition under which the code-page step on the way keeps it. The round trip is made on POSIX hosts only:
on Windows, where the process code page is UTF-8, and in the WASI build, the check is that the name is well formed, so
only the unpaired-surrogate rule applies there.

This departs from [ADR 0099](0099-canonical-utf16-text-boundaries.md) for write-back, for as long as #2837 is open.
ADR 0099 gives encoding to explicit boundary adapters, not to the compiler's code-page conversion, and has
Unix-family byte boundaries use strict UTF-8; the first answer is what it prescribes. This decision keeps the
code-page step in the path's split and makes the process code page the test of which names are written. The last
consequence below says how the departure ends.

## Consequences

- A run under `C` that creates `é.txt` in a `--copy-rw` directory now exits 1 and names the file, instead of exiting 0
  with a `?.txt` on the host and another file's content lost.
- The report line that names a skipped file is console text: under `C` it shows `?` for the very characters the file
  was skipped for, and so does the diff printed to standard output. The diff written with `--diff-file` is UTF-8 and
  keeps each name.
- Under ISO-8859-1 a sandbox `é.txt` is still written as the UTF-8 bytes C3 A9, which copy-in under the same locale
  reads back as `Ã©.txt`. That is copy-in's reading of host names, outside this decision, and #2837's question. Its
  worst effect is #2883's: an edit to a copied host file with such a name is written to a second file, as it was before
  this decision.
- A host volume that folds case or Unicode normalisation is outside this decision: two sandbox names such a volume
  holds for one are still written to one host file, each reported as written, and a new file can replace a host file
  whose name differs only by case (#2887). The rule here is about what the locale's encoding does to a name, not
  about what the volume does with it.
- Choosing the first answer later is a small change: if #2837 decides that a host name is always UTF-8 whatever the
  locale, the code-page part of the check goes, the path is split without the code page, and only the
  unpaired-surrogate skip stays. Copy-in would then need to read host names as UTF-8 under every locale, or the
  next run of the same command fails as described above.
