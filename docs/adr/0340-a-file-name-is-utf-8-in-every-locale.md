# A file name is UTF-8 in every locale

**Date:** 2026-12-25
**Area:** `runtime`, `cli`
**Refines:** [ADR 0280](0280-process-text-is-utf-8-in-every-locale.md): file names no longer keep the locale's code
page, and a path given on the command line or in a path variable is read from its own bytes.
[ADR 0262](0262-a-library-or-base-config-is-opened-only-by-the-utf-8-bytes-that-were-judged.md),
[ADR 0265](0265-write-back-skips-a-name-the-locale-cannot-spell-instead-of-writing.md) and
[ADR 0268](0268-copy-in-reads-a-host-name-as-its-utf-8-bytes-in-every-locale.md): their code-page refusals and skips
now meet only a malformed path, and ADR 0268's command-line host path that is not UTF-8 is a usage error (exit 2), not
exit 1. [ADR 0292](0292-confined-config-outputs-and-sandbox-paths-refuse-malformed-and.md): a confined output path
with a character the locale lacks, refused before the run under `C` and ISO-8859-1, is now written under its UTF-8
name.
**Related:** [ADR 0099](0099-canonical-utf16-text-boundaries.md),
[#2910](https://github.com/frostney/GocciaScript/issues/2910),
[#2907](https://github.com/frostney/GocciaScript/issues/2907),
[#2915](https://github.com/frostney/GocciaScript/issues/2915),
[#2888](https://github.com/frostney/GocciaScript/issues/2888)

## Context

A path is judged by the UTF-8 bytes of its text: the permission check, the module resolver's canonical path, copy-in's
listing and the pins all use them (ADR 0099, 0262, 0268). Until now, on Linux and macOS, the runtime library sent a
file name to the host in the locale's code page (ADR 0280 kept it so). Under ISO-8859-1 a module `./lib/é.js`
was looked up as the byte `E9`, not the bytes `C3 A9` the file has; under `C` it was looked up as `?`. So in a
locale that is not UTF-8:

- an import, an import map, a config `alias` and an entry file named with a non-ASCII character were not found, and
  a module whose name the locale spells differently could reach a file other than the one the read deny judged
  (#2910);
- a config's `log` or `sandbox.diff-file` was refused for a character the code page lacks, and `--diff-file dé.json`
  wrote a file named `dÃ©.json` (#2907);
- in a directory named `cé`, under `C`, no config was found, so the run went on without its limits or found a
  parent's config (#2915);
- a sandbox target compared through a `TStringList` lost an unpaired surrogate, so a config input and a command-line
  input with different targets took one key (#2888).

The issues asked for one rule at one place rather than a fix per call.

## Decision

On Linux and macOS a file name is the UTF-8 of its text in every locale, as it is on Windows (UTF-16) and WASI.

- **The one place.** `Goccia.ProcessEncoding` sets `DefaultFileSystemCodePage` and `DefaultRTLFileSystemCodePage` to UTF-8,
  as it does `DefaultSystemCodePage`. Every open, existence check, stat, listing, rename and delete of the runtime
  library then sends the bytes the path was judged by.
- **The locale's code page stays** for what the system exchanges as text: the console, the text of a command-line
  argument, the text of an environment variable (`GOCCIA_DUMP`'s function name among them), and the text a program
  puts in a child's environment (`Goccia.ProcessEncoding.LocaleCodePage`).
- **A path given on the command line** is read from the argument's own bytes as strict UTF-8 in every locale:
  `CLI.Parser` does so for each option that names a host path (`TOptionBase.NamesHostPath`, set by every path option
  and by every option that writes a file, an import scope's `node_modules=<dir>` and the whole of an `--alias`, its
  key included) and for the positional paths of the programs built on `Goccia.CLI.Application`; the `goccia` binary
  and `GocciaScriptLoaderBare` read their file the same way (`ParamHostPath`). An argument whose bytes are not UTF-8
  names no text, so it is a usage error with the reason, exit 2:
  `[<option>] <value>: the path's bytes are not UTF-8, and a file name is UTF-8 in every locale`, each byte of the
  value outside UTF-8 shown as `\xHH` in every locale (`Goccia.FileUtils.HostPathNotUTF8Message`).
- **An environment variable that holds a path** (`HOME` and the other trust store variables, `TMPDIR`, `PATH` for a
  child's program, `GOCCIA_TZDIR`, `GOCCIA_SNAPSHOT_OUT`, `FPC_TOOLCHAIN_ROOT`, `LD_LIBRARY_PATH`) is
  read as the UTF-8 of its bytes (`Goccia.ProcessEncoding.EnvironmentHostPath`); `LocaleEnvironmentVariable` is left to `build.pas`.
  A value whose bytes are not UTF-8 is read with U+FFFD for each such byte, so it names a directory that is not there:
  the run goes on, and the call that uses the variable fails to find it or, for the trust store, looks it up and writes
  it under that other name. Such a variable is not refused at the start, since most runs never read it.
- **A child process** gets its program, working directory and parameters as UTF-8 bytes (`TChildProcess`). Of its
  environment, a variable the program sets to a path goes as UTF-8, since the child reads it so
  (`TChildProcess.AddEnvironmentPath`: `TMPDIR` and the other temp variables `build.pas` gives a unit test program,
  `GOCCIA_SNAPSHOT_OUT`, and the `GIT_CEILING_DIRECTORIES` and `GIT_INDEX_FILE` the test262 runner gives git); a
  variable it sets to text goes in the locale's code page; and a variable it passes on from its own environment keeps
  the bytes it was given, in every locale, the C locale included (`TChildProcess.InheritEnvironment`).
- **A working directory whose name is not UTF-8** has no text. The runtime library would read it with U+FFFD for each
  such byte, which names another directory: a relative path, a config found from it and a scope given as `.` would
  each reach that directory. Every program built on `Goccia.CLI.Application` (GocciaRunner, GocciaTestRunner,
  GocciaBundler, GocciaBenchmarkRunner, GocciaREPL), `GocciaScriptLoaderBare` and the `goccia` binary ends after
  `--help` and before it resolves a path, with the directory's name and each byte that is not UTF-8 written as
  `\xHH`, exit 2 (`Goccia.FileUtils.HostWorkingDirectoryRefusal`). A working directory whose name the system does not give
  has no text either: deeper than the 4,096 bytes Linux's getcwd answers, or removed, the runtime library reads its
  name as whatever its buffer held, so these programs end the same way with the system's reason,
  `the working directory's name cannot be read: <reason>; run from another directory`.
  `TGocciaApplication.Run` itself does not check, so an
  embedder's application is not refused. This answers #2915's third bullet: in
  such a directory the run ends with the reason, for every call, rather than applying a config.
- **A name on disk that is not UTF-8** is not reached by a path: no text has its bytes. Copy-in refuses it with the
  reason, exit 1 (ADR 0268). Test and benchmark discovery leaves it out without a word, as it already
  did under a UTF-8 locale.
- **A sandbox target** is compared as its UTF-16 text after `.` and `..` are resolved, so an unpaired surrogate is not
  U+FFFD (#2888).

This is the outcome #2910, #2907 and #2915 preferred and ADR 0099 asks of Unix byte boundaries; it was chosen on
25 December 2026 for those issues.

### Not chosen

- **Re-reading each path through the locale's code page** (`HostPathFromCodePageText`, as ADR 0268 did for copy-in):
  a fix per call, and under `C` the text has already lost every byte above 7F, so it can only refuse.
- **Decoding every argument as UTF-8 first and the locale's code page only when that fails:** it would also change
  text arguments that are not paths, which ADR 0280 decodes in the locale's code page on purpose.
- **Carrying undecodable bytes through as lone surrogates (Python's `surrogateescape`):** ADR 0099 refuses a lone
  surrogate at every host boundary, and a second spelling of a path would need its own permission rules.

## Consequences

- Every row of #2910, #2907 and #2915 gives in `C`, `POSIX`, ISO-8859-1, ISO-8859-15 and with no locale variable the
  result it gives under `en_US.UTF-8`. `scripts/test-cli-apps.ts` runs those rows under each locale.
- `HostPathSurvivesEncoding`, `HostPathSurvivesCodePage`, `HostPathRefusal` and `HostPathCodePageRefusal` refuse only
  a path with an embedded NUL or an unpaired surrogate; they stay as guards of the code page setting. Write-back's
  code-page skips (ADR 0265) are no longer reached; their code is left for the work on `Goccia.SandboxHostInputs` (#2887,
  #2911, #2913), and their tests set the file-system code page themselves. The "the config's directory has a name that
  is not UTF-8" refusal (ADR 0268) is removed: a config's path is text, since a program does not start in a directory
  whose name is not UTF-8.
- `HostPathFromCodePageText` is removed: nothing needs a path re-read through the locale's code page.
- A file whose name a program in a single-byte locale wrote in that locale's bytes (`E9` for `é`) is not found by its
  text; it is found by a path only once it is renamed to UTF-8. Such a name was already refused by copy-in.
- A config trusted under ISO-8859-1 from a directory with a non-ASCII name was stored under the path the locale's
  code page read (`dÃ©` for `dé`). It is now looked up by its UTF-8 path, so it is asked about once more. The old
  entry stays in the store, where an older binary under that locale still honours it: `--list-trusted` shows it under
  its old path, marked `(missing)`, and `--untrust` removes it by that path or by a directory above both entries, so
  revoking the new entry alone leaves it.
- What worked before and is now refused or not found:
  - in a directory whose name is not UTF-8, every program stops with exit 2, in every locale; the REPL ran there
    before in every locale, and GocciaBundler and `goccia` under UTF-8 and ISO-8859-1, reading a relative path from
    that directory, though a path joined to the directory's name reached another directory;
  - under ISO-8859-1, a path argument typed in that locale's bytes (`E9` for `é`) is a usage error, a test or benchmark
    file whose name is in Latin-1 bytes is no longer discovered, and a path variable in those bytes
    (`HOME=/home/jos\xE9`) names another directory.
- Under ISO-8859-1 and ISO-8859-15 a file name the console prints (`Running script (bytecode): é.js`, the bundler's
  `Compiled to` line) is written in the locale's bytes, `E9`, where it was `C3 A9`: the name is text now, and the
  console writes text in the locale. A config trusted from a directory with a non-ASCII name under ISO-8859-1 is
  untrusted again, so a run with no terminal and no `--yes` fails with exit 2 until it is trusted once more. An
  import scope's provider form written in Latin-1 bytes is refused with the path's message, and so is a stray
  positional argument of the REPL, or a second input beside stdin, whose bytes are not UTF-8: the parser refuses it
  before the program can say what else is wrong with it. A refused path argument waits for the whole command line,
  so `--help` anywhere on it still answers.
- `--module`'s name is read as text, as before, though a name such as `./é.js` can stand for a file beside its base;
  under a single-byte locale such a name typed on the command line does not match the import that spells it. A
  config's `module` entries, which are UTF-8 text, do.
- A text argument that is not a path is decoded as before (ADR 0280), and so is a text environment variable.
- The development tools that parse `ParamStr` themselves (the fuzz and compliance runners, `build.pas`) still read
  their arguments through the locale's code page; the build runs them on ASCII paths, where the two agree. The
  test262 runner reads an argument whose bytes are UTF-8 as that text, since it gives its workers their paths as
  UTF-8 (`TChildProcess`).
