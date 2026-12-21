# The process holds text as UTF-8 in every locale on Linux and macOS

**Date:** 2026-12-19
**Area:** `runtime`, `cli`
**Refines:** [ADR 0268](0268-copy-in-reads-a-host-name-as-its-utf-8-bytes-in-every-locale.md): a config's `alias`
target no longer arrives with `?` for a character the locale lacks. ADR 0268 and
[ADR 0265](0265-write-back-skips-a-name-the-locale-cannot-spell-instead-of-writing.md) left #2837 to decide whether
the runtime library sends file names as UTF-8 whatever the locale; it does not.
**Related:** [ADR 0099](0099-canonical-utf16-text-boundaries.md),
[ADR 0262](0262-a-library-or-base-config-is-opened-only-by-the-utf-8-bytes-that-were-judged.md),
[Tooling — AnsiString RTL Calls and the Process Code Page](../contributing/tooling.md#ansistring-rtl-calls-and-the-process-code-page),
[#3015](https://github.com/frostney/GocciaScript/issues/3015),
[#2837](https://github.com/frostney/GocciaScript/issues/2837)

## Context

The engine's text is UTF-16 (`{$mode delphiunicode}`), but FPC's runtime library keeps some text as AnsiStrings:
the result of `Format`, an `Exception`'s `Message` and a `TStringList`'s items among them. It converts to and from
them through the process code page. On Linux and macOS `ProcessEncoding` took that code page from the locale, as it
did the code page of file names and of the standard text files: UTF-8 as a rule, ASCII under `C` and `POSIX`, and
ISO-8859-1 or ISO-8859-15 when the locale names one. So in a single-byte locale every character the code page
lacks became `?` wherever text crossed one of those AnsiStrings, although nothing was written to the host there.
Under `LC_ALL=C`, a `goccia.json` with `{"jobs": "é中"}` reported `Invalid integer value for --jobs: ??` in
`GocciaRunner`'s `--output=json` envelope, which is UTF-8 in every locale (#3015). The loss was in raising the error,
not in reading the config or in writing the JSON. Windows had no such loss: `ProcessEncoding` makes UTF-8 its code
page for those conversions.

Issue #2837 found the same loss in text a script reads: under `C` a module that exports `déjà` could not be imported,
and a TOML, YAML or JSON module lost its non-ASCII keys. It named the choice: `ProcessEncoding` documented `C` and `POSIX`
as ASCII for the process, and changing that was a decision of its own. On 19 December 2026 the maintainer chose this
one, for #3015.

## Decision

On Linux and macOS the process holds text as UTF-8 in every locale, as on Windows and WASI. The locale's code page
is kept only for what the system exchanges as bytes in the locale:

- **Text.** `DefaultSystemCodePage` is UTF-8, and the string manager resolves `CP_ACP` to UTF-8. An AnsiString
  made from text holds UTF-8, so text crosses `Format`, `Exception.Message`, `TStringList` and `StringReplace` with
  every character; only a lone surrogate, which UTF-8 cannot hold, becomes U+FFFD.
- **File names.** `DefaultFileSystemCodePage` and `DefaultRTLFileSystemCodePage` stay the locale's code page, so a
  name the runtime library sends to the host is converted as before. The rules of ADR 0099, 0262, 0265 and 0268 on
  host paths are unchanged: `HostPathSurvivesEncoding` and `HostPathSurvivesCodePage` still judge a path against
  that code page. This answers the question ADR 0265 and ADR 0268 left to #2837: the runtime library still sends
  a file name in the locale's code page, so write-back keeps its code-page skips and ADR 0265's exception to ADR
  0099 stays, while copy-in still reads a host name as its UTF-8 bytes (ADR 0268). Where ADR 0262, 0265 and 0268
  say "process code page", they mean this file-name code page, which is still the locale's.
- **Console text.** The standard text files keep the locale's code page, so console output under `C` still writes
  `?` for a character ASCII lacks. A report for another program to read is UTF-8, as before.
- **The command line and the environment.** On Linux and macOS a program receives its arguments and environment
  as bytes in the locale's code page, and starts a child process with them in that code page. The runtime library's
  `ParamStr`, `GetEnvironmentVariable` and `GetTempDir` give those bytes labelled as UTF-8, so they are decoded
  explicitly (`ProcessEncoding.TextFromLocaleBytes`):
  - `CLI.Parser` decodes each argument, and `LocaleParamStr` an argument for the programs that read `ParamStr`
    (the `goccia` engine binary, `build.pas`, and the test262, fuzz and compliance runners).
  - `LocaleEnvironmentVariable` reads a variable that carries a path or text: `HOME` and the other trust store
    variables, `FPC_TOOLCHAIN_ROOT`, `GOCCIA_TZDIR`, `GOCCIA_SNAPSHOT_OUT`, `GOCCIA_DUMP`, `LD_LIBRARY_PATH` and
    every variable `build.pas` reads; `HostTempDirectory` reads `TMPDIR` through `GetTempDir`.
  - `TChildProcess` gives a child its executable, working directory, parameters and environment in the locale's
    code page when it starts the program from `Executable`, as every caller here does; a start from
    `ApplicationName`, `CommandLine` or a new console is left to `TProcess`. It makes those bytes before the fork, and the child changes directory and execs the program from
    them, since `TProcess` would convert the directory's and the program's names in the child, where a conversion
    can wait on a lock another thread held at the fork.

## Consequences

- An error message keeps every character in every locale until it is written: the JSON envelope carries it whole,
  and the console writes it in the locale's code page. `scripts/test-cli-output-encoding.ts` checks a config value's
  and a config path's error under `C` and ISO-8859-1.
- Text a script reads is the same in every locale: under `C` and ISO-8859-1 a module exports `déjà`, a TOML, YAML or
  JSON module keeps its non-ASCII keys, and an error's message keeps the characters the script passed in (#2837).
  `scripts/test-cli-apps.ts` compares those under no locale variable, `C` and ISO-8859-1.
- Text from a config reaches the code that uses it whole: a config `alias` to a sandbox file named `€.js` resolves
  under `C` and ISO-8859-1, where the option list used to turn `€` into `?`.
- A command-line argument arrives as it did before in every locale: under ISO-8859-1 the byte E9 is `é`, and under
  `C` a byte above 0x7F is U+FFFD in the text, which is the `?` ADR 0268 describes once it is sent back out as a
  file name in ASCII. `scripts/test-cli-output-encoding.ts` checks both through the JSON envelope. A child process
  gets the bytes it got before.
- The command line and the environment are decoded from the locale's code page, as the runtime library did before,
  not as the strict UTF-8 that ADR 0099 sets for the engine's own byte boundaries; ADR 0268's copy-in still reads a
  host name as its UTF-8 bytes.
- An AnsiString still turns a lone surrogate into U+FFFD, since UTF-8 cannot hold one, so code that must keep every
  code unit, such as a sandbox name or a report's text, still keeps it out of `TStringList` and `Format`.
- A test that simulates a locale (`UseProcessCodePage` in `TestingPascalLibrary`) sets only the file-system code
  pages; the system code page stays UTF-8.
- New code that takes bytes from the system outside a file name, such as another environment variable with a path
  in it, decodes them with `TextFromLocaleBytes`, `LocaleParamStr` or `LocaleEnvironmentVariable`, and starts a
  child through `TChildProcess`.
