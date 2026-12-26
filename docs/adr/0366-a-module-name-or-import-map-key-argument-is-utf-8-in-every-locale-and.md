# A module name or import-map key argument is UTF-8 in every locale, and write-back has no locale skip

**Date:** 2026-12-26
**Area:** `cli`, `sandbox`
**Refines:** [ADR 0340](0340-a-file-name-is-utf-8-in-every-locale.md): `--module`'s name, which it left as text, and
`--add`, `--remove` and `--update`, which it did not name, are read from the argument's bytes as UTF-8.
[ADR 0265](0265-write-back-skips-a-name-the-locale-cannot-spell-instead-of-writing.md): write-back's code-page
skips, which ADR 0340 left unreached, are removed.
**Related:** [ADR 0280](0280-process-text-is-utf-8-in-every-locale.md),
[ADR 0268](0268-copy-in-reads-a-host-name-as-its-utf-8-bytes-in-every-locale.md),
[#3627](https://github.com/frostney/GocciaScript/issues/3627)

## Context

ADR 0340 reads a path on the command line from the argument's bytes as UTF-8 in every locale, and so the whole of an
`--alias`, its key included. It left four arguments that name a module or an import-map key decoded in the locale's
code page, as text (ADR 0280):

- the name in `--module <name>=<source>`, which ADR 0340 names as left;
- `--add <key>=github:<owner>/<repo>@<ref>[/<path>]`;
- `--remove <key>`;
- `--update=<key>,…`.

Under `C`, `POSIX`, ISO-8859-1 or ISO-8859-15, a name given as UTF-8 bytes, as a script or a UTF-8 terminal gives it,
became other characters (`./Ã©.js` or two U+FFFD for `./é.js`). It then matched neither the import that spells it nor
the `goccia.json` entry that spells it: `--module=./é.js=…` left the import `./é.js` not found, and `--remove é` said
the import map has no entry. A config's `module` entries are UTF-8 text, so the same definition worked from the config
and failed from the command line. For the same bytes, `--alias` read `é` while `--remove` read `??` (#3627).

ADR 0340 also made the file-system code page UTF-8 in every locale. Write-back still judged each name against that
code page and skipped one it could not spell, with the advice to run under a UTF-8 locale. After a name has passed the
unpaired-surrogate check, a UTF-8 code page spells it, so no run reached those skips. Only unit tests that set another
code page did.

## Decision

- **A module name is read as UTF-8.** On the command line, the part of `--module`'s value before the first `=` is read
  from the argument's bytes as UTF-8 in every locale (`TOptionBase.ModuleNameBeforeEquals`):
  - An import spells the name in UTF-8, and a relative name such as `./é.js` names a file beside its base.
  - What follows the `=`, the source or the descriptor, stays text in the locale's code page, as `--global`'s value
    does (ADR 0280).
  - A name whose bytes are not UTF-8 is a usage error, exit 2, with a path argument's message. The message shows only
    the name's bytes.
- **An import-map key is read as `--alias`'s is.** `--add`, `--remove` and `--update` name the keys of the import map
  `--alias` adds to, and a path key spells a file name. Each is read whole as UTF-8 (`NamesHostPath`), so the same
  bytes name the same entry for all four options.
- **Write-back writes every well-formed name.** The code-page skips (`swaSkipNameNotInCodePage`,
  `swaSkipHostPathNotInCodePage`) and the check of a pinned input's route are removed, with their report lines and
  their advice. Write-back relies on the UTF-8 file-system code page, as every other file call does since ADR 0340.
  A name with an unpaired surrogate is still skipped, and the run fails (ADR 0099).

These are the expected behaviours #3627 asks for. They were chosen on 26 December 2026 for that issue.

### Not chosen

- **Reading only a relative or absolute `--module` name as UTF-8:** it is two rules for one value. A bare name such as
  `host:é` is matched against an import's UTF-8 text in the same way.
- **Reading the whole `--module` value as UTF-8, as `--alias`:** the source is text a script reads, so source typed in
  a single-byte locale would become a usage error.
- **Keeping write-back's code-page skips as a guard:** every other file call relies on the code page that
  `Goccia.ProcessEncoding` sets. A guard that only write-back has, with advice that changes nothing, protects nothing
  the other calls lack. `HostPathSurvivesCodePage` and `HostPathCodePageRefusal` stay for their other callers
  (ADR 0340).

## Consequences

- Each row of #3627 gives under `C`, `POSIX`, ISO-8859-1, ISO-8859-15 and with no locale variable what it gives under
  `en_US.UTF-8`, and `scripts/test-cli-apps.ts` checks those rows under each locale.
- What worked before and is now refused: under ISO-8859-1 or ISO-8859-15, a `--module` name, an `--add` value or a
  `--remove` or `--update` key typed in that locale's bytes (`E9` for `é`) is a usage error. The same was already true
  of `--alias` and of every path argument.
- A `--module` source typed in a single-byte locale's bytes is read as before.
- The development tools that ADR 0340 left reading their arguments in the locale's code page (`build.pas`, the fuzz and
  compliance runners) still do. So do the text arguments that name no module or file: `--global`, the `--allow-net`
  and `--deny-net` hosts, and `--module`'s source.
- Write-back's report no longer has the lines `has a character in its name that this locale's encoding cannot spell`
  and `has a character in its path that this locale's encoding cannot spell`. A pinned input no longer gives the pin
  problem `its path has a character that this locale's encoding cannot spell`.
