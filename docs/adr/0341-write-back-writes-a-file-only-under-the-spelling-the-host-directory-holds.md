# Write-back writes a file only under the spelling the host directory holds

**Date:** 2026-12-25
**Area:** `sandbox`, `permissions`, `cli`
**Related:** [ADR 0119](0119-host-applied-sandbox-write-back.md),
[ADR 0265](0265-write-back-skips-a-name-the-locale-cannot-spell-instead-of-writing.md),
[Permissions — Write-back](../permissions.md#write-back),
[#2887](https://github.com/frostney/GocciaScript/issues/2887)

## Context

The sandbox's file system tells names apart by their exact spelling: `/tree/README.md` and `/tree/readme.md` are two
files. Some host volumes do not. macOS's default volume and Windows fold letter case, and macOS also treats a
composed `é` (U+00E9) and `e` followed by a combining accent (U+0301) as one name.

Write-back ([ADR 0119](0119-host-applied-sandbox-write-back.md)) sent each changed file to the host under its sandbox
name and never asked how the host directory spelled it. On such a volume a script that created `readme.md` beside a
host `README.md` replaced the host file, and two new sandbox files the volume holds for one were written to one host
file. Both runs reported every file as written and exited 0, and the diff listed only creates.
[ADR 0265](0265-write-back-skips-a-name-the-locale-cannot-spell-instead-of-writing.md) left this case open.

There are two ways to learn whether a name would land on a file under another spelling:

1. **Ask the volume.** Find out whether it folds case or normalisation (`pathconf` on macOS, a flag per directory on
   Linux), and compare names under its rules. Each file system has its own rules: APFS folds normalisation even when
   it keeps case, and Linux folds per directory.
2. **Ask the directory.** When the name already exists in the directory the write goes to, check that the directory
   lists it spelled exactly so, byte for byte.

## Decision

The second. For each name of the path below a directory input, the file's own name included, write-back checks
the host directory it writes into when that name already exists there. When the directory holds the name under
another spelling, the file is skipped with `the host directory already has README.md, which its volume does not tell
apart from readme.md`. It counts as skipped, and the run exits 1, as a refused link does. Other files are still
written.

- **Two new names held as one.** Of two new sandbox files whose names the volume holds for one, the first in the
  report's order is written and the second is skipped.
- **A rename that only changes case** is skipped the same way, because write-back never deletes or renames the old
  name.
- **The input's own path** is the one the user named on the command line or in a config, and copy-in read it under
  that spelling. It is not checked, and neither is a file input's own name.
- **On POSIX** the check lists the directory, looking each entry up by its inode. To keep a write-back of many files
  into one directory from listing it once per file, one write-back keeps each directory's listing and trusts it only
  for a name it holds exactly; any other name lists the directory again, and names write-back creates are added. A
  directory the write itself makes is not checked: the volume may store its name otherwise (HFS+ decomposes it).
- **On Windows**, `FindFirst` on the name answers the spelling the directory holds, also when the lookup found the
  file by its short 8.3 name or with trailing dots or spaces dropped, so those are refused too.

The rule needs no knowledge of the volume. Where names keep their case, a lookup never finds another spelling, and
both files are written as before.

## Consequences

- A script that creates `readme.md` beside a host `README.md` on macOS now exits 1, names the file and leaves
  `README.md` as it was. The diff still lists the create, as it lists every change the script made.
- On a case-sensitive APFS volume the case rows write both files, but composed and decomposed names are still refused,
  because APFS folds normalisation there too.
- The listing a write-back keeps can be stale for a name it holds: if another process renames `README.md` to
  `readme.md` during the write-back itself, a write to `README.md` replaces that file. This is the same file the
  sandbox copied, and only a change on the host during the write-back's own milliseconds can cause it.
- A Linux directory with case folding switched on (`chattr +F`) and a case-folding mount such as FAT are covered by the
  same check, since it asks the directory and not the volume.
