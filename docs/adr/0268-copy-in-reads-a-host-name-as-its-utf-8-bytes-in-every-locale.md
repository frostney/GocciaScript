# Copy-in reads a host name as its UTF-8 bytes in every locale

**Date:** 2026-12-09
**Area:** `sandbox`, `permissions`, `cli`
**Refines:** [ADR 0265](0265-write-back-skips-a-name-the-locale-cannot-spell-instead-of-writing.md), whose third
consequence, that copy-in reads `é.txt` back as `Ã©.txt` under ISO-8859-1 and an edit goes to a second file, no
longer holds
**Related:** [ADR 0099](0099-canonical-utf16-text-boundaries.md),
[ADR 0119](0119-host-applied-sandbox-write-back.md),
[ADR 0262](0262-a-library-or-base-config-is-opened-only-by-the-utf-8-bytes-that-were-judged.md),
[Permissions — Copy inputs](../permissions.md#copy-inputs),
[Permissions — Write-back](../permissions.md#write-back),
[#2883](https://github.com/frostney/GocciaScript/issues/2883),
[#2837](https://github.com/frostney/GocciaScript/issues/2837),
[#2871](https://github.com/frostney/GocciaScript/issues/2871)

## Context

Sandbox mode read a host name on the way in through the process code page and wrote it back as UTF-8. Copy-in listed
a directory with `FindFirst`, judged each entry with `fpLStat` on a `string` and read it after
`ToSingleByteFileSystemEncodedFileName`. Each of those converts through `DefaultFileSystemCodePage`, which
`ProcessEncoding` takes from the locale's name. Write-back (`ReplaceHostFileBeneath`) and the input pins
(`TryHostDirectoryIdentity`, `ResolveHostRealPath`) send a name's UTF-8 bytes. So the two directions read the same
bytes differently whenever the locale is not UTF-8:

- **ISO-8859-1 and ISO-8859-15.** The host bytes `C3 A9` of `é.txt` became the sandbox name `Ã©.txt`. An edit to it
  was written to a second host file, `C3 83 C2 A9 .txt`; the original was left unchanged, the report named the edit
  as written, and the run exited 0. A file given on the command line (`--copy-rw fé.txt`) did the same.
- **`C` and `POSIX`.** The name became `??.txt`, which names no file: the copy ended with
  `Copy path could not be read: <dir>/tree/??.txt (No such file or directory)`, naming a file that does not exist and
  giving no reason.

Paths from outside the listing were mixed too: a command-line path and the working directory are code-page text,
a config's `copy` and `copy-rw` entries are UTF-8 text from the file, and the existence checks, `ExpandFileName` and
the pins took either kind through whichever call they used.

The issue, #2883, named two ways out, each in line with a rule the repository has:

1. **Read every host name as UTF-8.** Copy-in reads a host name as its UTF-8 bytes in every locale, as write-back
   already writes it and as [ADR 0099](0099-canonical-utf16-text-boundaries.md) prescribes for Unix-family byte
   boundaries. A name that is not UTF-8 is refused with the reason.
2. **Refuse a non-ASCII name under these locales**, as
   [ADR 0262](0262-a-library-or-base-config-is-opened-only-by-the-utf-8-bytes-that-were-judged.md) refuses a library
   whose name changes in the code page.

## Decision

The first. On POSIX hosts every reader of a host name on the way into the sandbox uses its UTF-8 bytes:

- **The listing.** `ListHostDirectory` (`FileUtils`) reads a directory with `opendir` and `readdir` on the
  directory's UTF-8 bytes. It decodes each name as strict UTF-8 and marks the names that are not UTF-8, so
  `CopyDirectoryContents` stops the copy at the first one it meets with
  `Copy path has a name that is not UTF-8 (not supported): <path>`, its bytes outside UTF-8 written as `\xHH`.
- **The type check and the read.** `CopyEntryKind` calls `lstat`, and `ReadRegularHostFileBytes` opens the file, on
  the name's UTF-8 bytes.
- **Command-line paths.** The host and sandbox parts of `--copy` and `--copy-rw`, `--entry`, the positional entry
  and each `--alias` value are re-read as the UTF-8 of the bytes they arrived as (`HostPathFromCodePageText`), the
  working directory included. A host path that is not UTF-8 is refused (exit 1); a sandbox path or an alias that is
  not is a usage error (exit 2). These bytes reach sandbox mode as they were given only under ISO-8859-1 and
  ISO-8859-15: under a UTF-8 locale the runtime library has already made each one U+FFFD, and under `C` or `POSIX`
  `?`, so there the path is not found. The aliases go to the resolver as text (`TUnicodeStringList`): a `TStringList`
  keeps each string in the process code page, which under ISO-8859-1 has no `€`.
- **Config paths.** A config's `copy`, `copy-rw` and `diff-file` values are UTF-8 text already and are not read a
  second time. A relative entry is joined to the config's directory read the same way (`SandboxConfigHostPath`), and
  is refused when that directory's name is not UTF-8 (exit 2). The reason is kept with the request and raised where
  sandbox mode uses the entry, so a run that ignores the config's requests, a run that has not accepted them and a
  program that does not use the section (`GocciaTestRunner`) are not stopped by the name. The input pins read the
  config's path the same way, so an absolute `copy-rw` entry of such a config is refused where it is pinned (exit 1).
- **A config's `alias`** is UTF-8 text too, and is not read a second time either, but it is not fixed here: the
  option list that carries it to the resolver is a `TStringList`, so a target with a character the code page lacks
  still arrives with `?` in its place (`alias resolved to "/lib/?.js"`): any non-ASCII character under `C`, and `€`
  under ISO-8859-1. [#2910](https://github.com/frostney/GocciaScript/issues/2910) tracks module names that come from
  UTF-8 text.
- **Existence checks.** The command line's and the config's checks that an input exists call `stat` on the UTF-8
  bytes (`UTF8HostFileExists`, `UTF8HostDirectoryExists`).

`ExpandFileName` is left as it is: on a `UnicodeString` it keeps every character of the path it is given, and only
the working directory it adds to a relative path comes through the code page. Every path that reaches copy-in is
already absolute.

Write-back keeps ADR 0265's rules as they are, and applies the code-page rule to the part of an input's own path
that the write still spells through the code page:

- A file input whose own name has a character the code page cannot spell is skipped with
  `has a character in its path that this locale's encoding cannot spell, skipped (run under a UTF-8 locale to write it
  back)`, counted as skipped, and the run exits 1.
- A config input whose route from the config's directory has such a character cannot be pinned, with the reason; as
  for any input that cannot be pinned, once the run changes a file under it nothing is written and the run exits 1.
- A command-line directory input is opened by its UTF-8 bytes and the write walks only the names below it, so its
  own path may have such a character: `--copy-rw d€` under ISO-8859-1 writes its files. A name below a directory
  input keeps ADR 0265's reason, `has a character in its name`.

Windows and the WASI build keep their calls: Windows lists and opens names through the wide-character API, and WASI's
code page is UTF-8, so `FindFirst` already reads a name as UTF-8 there.

The second way was not chosen. It ends the second file, but it refuses `--copy` and `--copy-rw` of `é.txt` under
ISO-8859-1 and ISO-8859-15, which both spell `é`, and under `C` it still has to read the name correctly to give a
true reason. It also keeps
the code page as the meaning of a host name, which ADR 0099 gives to strict UTF-8. The first way makes `--copy` and
`--copy-rw` see the same names in every locale and leaves a refusal only where a name has no UTF-8 reading or the
write cannot spell it.

## Consequences

- Under ISO-8859-1 and ISO-8859-15 the script sees `é.txt`, and its edit replaces the host file it came from; no
  second file is written. ADR 0265's third consequence, that copy-in reads such a name back as `Ã©.txt` and writes an
  edit to a second file, no longer holds.
- Under `C` the script sees `é.txt`, and its edit is skipped at write-back with ADR 0265's reason; the run exits 1
  and the host file is unchanged. `swaSkipNameNotInCodePage` stays reachable: under `C` for any non-ASCII name, and
  under ISO-8859-1 for a character outside Latin-1 such as `€`.
- What this gives up: a host file whose name is not UTF-8, such as `e9 2e 74 78 74` written by a Latin-1 program, can
  no longer be copied in; before, ISO-8859-1 read it as `é.txt`. Such a name is refused with the reason rather than
  read under one locale and lost under another. A command-line argument that a Latin-1 terminal typed as Latin-1
  bytes is refused too, with a message of its own; a config names the same file in UTF-8. So is a relative host path
  of a run started in a working directory whose own name is not UTF-8, the entry file included, while the path stays
  below that directory: it is joined to the directory's name, and under ISO-8859-1 and ISO-8859-15 such a run worked
  before. An absolute path elsewhere, and a relative one that leaves the directory through `..`, do not pass through
  the name and are read as before. A config in such a directory loses its relative `copy` entries under those two
  locales, where they were applied before; its relative `copy-rw` entries were already refused there, as
  `is not a directory`. Under a UTF-8 locale and `C` a path below such a directory already ended with a path that is
  not found.
- Under `C` and `POSIX` the runtime library turns each non-ASCII byte of a command-line argument into `?` before
  sandbox mode reads it, so `--copy-rw dé` is still `copy path does not exist: <dir>/d??`. That is the argument
  decoding of #2837 and outside this decision; a config entry or a UTF-8 locale names the file.
- A config input with a non-ASCII host path is now found under every locale (under `C`, while the config's own
  directory has an ASCII path). In a locale that cannot spell that path its edits are not written, by the write-back
  rules above: a directory input cannot be pinned, so nothing is written, and a file input in the config's own
  directory is skipped on its own.
- A config with a `sandbox` section in a directory with a non-ASCII name, trusted under ISO-8859-1 or ISO-8859-15
  before this decision, is reported as `changed since trusted` once and has to be trusted again: the request a user
  trusts names each input's host path, whose text is now the UTF-8 reading.
- Copying in takes the same time: a directory of 20,000 small files copied in 334 ± 11 ms before and 327 ± 21 ms
  after (15 runs each under a UTF-8 locale, macOS arm64).
- If #2837 decides that a host name is always UTF-8 whatever the locale, write-back can split its path without the
  code page, and both code-page skips go; copy-in already reads names that way.
