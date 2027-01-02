# CLI Conventions

*Argument, stdin, exit-code, stream, and help conventions shared by the Goccia command-line binaries.*

## Executive Summary

- **No-argument rule** — a command that defaults its input to stdin must print help and quit when run with no input at an interactive terminal, never block reading it
- **Stdin** — implicit for pipes and redirects, explicit via `-`, only ever the sole input, and UTF-8 whatever the locale
- **Exit codes** — `0` success, `1` failure, `2` unusable invocation, `70` an engine fault stopped the run
- **Streams** — machine-readable output modes own stdout; new diagnostics go to stderr
- **Help** — every option is described by its own declaration, so `--help` is generated, not hand-maintained

## The no-argument rule

Several binaries take their program source from standard input when no path is given. Without a guard, running one bare at a terminal blocks reading it until the user signals end of input — Ctrl-D on a Unix console, Ctrl-Z then Enter on a Windows one — and the command looks hung, with no output explaining why. `EndOfInputKeys` in `Goccia.CLI.Stdin` is the single source for that key sequence, so the hint printed at runtime always names the right one for the platform.

[The Command Line Interface Guidelines](https://clig.dev/) state the rule plainly: if a command expects something piped to it and stdin is an interactive terminal, it should display help immediately and quit, rather than just hanging the way `cat` does.

So, for every stdin-defaulting binary:

| Invocation | stdin | Behavior |
|---|---|---|
| no input arguments | interactive terminal | print help + hint to **stderr**, exit `2` |
| no input arguments | pipe, redirect, or closed | read the program from stdin |
| `-` as the sole input | anything, terminal included | read the program from stdin |
| one or more paths | anything | read those paths, ignore stdin |

`-` is the documented escape hatch: passing it opts back in to reading the terminal, so the blocking behavior is still reachable on purpose.

### Where the rule lives

The decision is a pure function in `Goccia.CLI.Stdin`, taking three booleans — has input arguments, has an explicit `-`, stdin is a terminal — and returning what the command should do. Keeping it free of I/O is what makes the whole matrix unit-testable without a real terminal; the platform TTY probe sits beside it but is never called from it.

`TGocciaCLIApplication` applies the decision once for every subclass. A command opts in by overriding `StdinUsage`; the default opts out, so commands that never source a program from stdin are untouched. Binaries with their own argument parser call the same decision function directly rather than restating the policy.

Do not re-derive the rule per binary. A second copy will drift.

### Testing it

CI cannot allocate a pseudo-terminal from the CLI harness, so the split is:

- The decision matrix is covered by Pascal unit tests over the pure function.
- `scripts/test-cli-apps.ts` covers every **non**-terminal path — piped stdin, closed stdin, explicit `-` — plus the `--help` text. These are the paths the rest of the test harness depends on, and they must stay byte-for-byte unchanged.
- The terminal path is verified by hand under a pty. The `script` invocation differs by platform:
  - BSD/macOS: `script -q /dev/null ./build/GocciaTestRunner < /dev/null`
  - Linux (util-linux): `script -q -c "./build/GocciaTestRunner" /dev/null < /dev/null`

## End of options

In a program built on `TGocciaCLIApplication`, `--` ends the options: every argument after it is an input path, also one that starts with `-`. `GocciaRunner -- -app.js` runs the file `-app.js`.

## Stdin conventions

- **`-` means standard input.** It is recognized by `IsStdinPath` and is the only spelling; a file literally named `-` is not addressable and must be passed as `./-`.
- **Stdin is only ever the sole input.** Mixing `-` with file paths is rejected rather than silently interleaved, because the ordering of a stream against on-disk files is not meaningful.
- **Stdin is UTF-8, as a source file is.** `Goccia.StandardInput` reads it as bytes and decodes them as UTF-8 whatever the locale, never through the RTL's `ReadLn`, which decodes with the locale's code page (ASCII under `LC_ALL=C`) or, on Windows, the console's input code page. A Windows console is read as UTF-16 with `ReadConsoleW`, up to the Ctrl-Z that ends its input. Bytes that are not UTF-8 fail as a file's do, naming `<stdin>`. A source list that is copied or split, such as a `--multifile` section, keeps its text (`CopySourceLines`, `CreateFileTextLines`), because a `TStringList` line holds an `AnsiString`, which loses a lone surrogate.
- **Source read from stdin is named `<stdin>`.** Diagnostics, JSON envelopes, and source maps all use that name, so error output is stable regardless of how the source arrived.
- **Implicit stdin is for pipes.** It exists so `goccia < app.js` and `producer | goccia` work without ceremony. It is not an interactive input mode — that is what `GocciaREPL` is for.
- **Pipe paths are read as streams.** An explicit path naming a pipe (such as `<(...)`, a named pipe, or `/dev/stdin`) is read to end of file like standard input, with no separate byte or time bound beyond a caller's own limit (such as the bytecode file cap). A pipe is read once: a `--config` that names one keeps its text for its `modules` and `module` keys, a config whose `extends` names anything but a regular file is refused with that path, and an input each engine reads for itself (`--globals`, `--import-map`, `--modules`, `--host-environment`) is refused, naming the option and the path, when it is not a regular file and the run can make more than one engine: more than one path, a directory, `--multifile`, `--heap-snapshots` (each object is restored in an engine set up as the file's), or sandbox mode (each `runScript` child is an engine that reads the import map and the command line's `--modules` again). A root config's `import-map`, `globals`, `modules` and `host-environment` paths are checked against that config's directory, where the engines read them, and the `modules` of the root config and of each config it extends, without those an [empty array](../build-system.md#configuration-file-gocciajson) clears, are checked even beside a command-line `--modules`, since the engines read both; only the root config's are checked, so a `modules` or `host-environment` pipe named in a per-file config is still read by each file. Within one engine, a pipe read as a module, a manifest or a bytecode file is read once and its bytes kept, so a second import of it, or a manifest named twice, gets the same bytes. With `--coverage`, a pipe's line listing comes from the text `--multifile` holds for it, and otherwise a note says why there is none. Directory discovery skips non-regular files so an unattended FIFO inside a directory never hangs a run, and sandbox copy-in keeps refusing non-regular files.

## Exit codes

The codes actually in use, which new commands should follow:

| Code | Meaning |
|---|---|
| `0` | Success |
| `1` | The work was attempted and failed — a script threw, a test failed, a path did not exist, an option value was invalid |
| `2` | The command could not be run as invoked — no input at a terminal, a missing required argument, a removed flag or config key, a value given to a boolean flag, an `--allow-*` or limit the binary cannot honor, a command-line-only key or malformed `permissions` block in a config file, a config whose permission requests are not trusted, `--trust` without confirmation, an unknown option, an option without the value it needs, options or inputs that cannot be combined |
| `70` | An engine fault stopped the run: every application, after the two `Engine fault:` lines on stderr |

Code `70` is sysexits' `EX_SOFTWARE`, "an internal software error has been detected", and it says something `1` cannot: the run stopped because the engine caught itself in an unsound state (a use-after-free, an invalid dereference, a broken heap, a failed internal assertion — see [ADR 0109](../adr/0109-engine-integrity-faults-are-uncatchable.md)), so no result the process produced should be believed. `1` means the opposite — the work was done and the answer is "failed". A harness that only distinguishes zero from non-zero keeps working unchanged; one that reports build health should surface `70` separately, because a suite that aborted is not a suite that failed.

Every application stops at the first fault: it writes two lines starting `Engine fault:` to stderr, the first naming the exception's class, the file or application it surfaced in and its message, then exits `70` without a summary or report, and the test runner starts no further file ([ADR 0201](../adr/0201-every-application-stops-on-an-engine-fault.md)). Three keep a contract of their own: `GocciaFuzzHarness` exits `1` for anything that escapes the engine (its fuzzer counts that as a crash), `GocciaTest262Runner` grades a fault inside a case as that case's `crash` outcome, and `GocciaTOMLComplianceRunner` and `GocciaYAMLComplianceRunner` record a case worker's fault as an infrastructure result.

Code `2` is the narrower one: it means the process did no work because the invocation itself was unusable. `GocciaTOMLComplianceRunner` and `GocciaYAMLComplianceRunner` use it for an unusable invocation.

Raise `TCLIUsageError` (in `CLI.Options`, from lwpt's `cli` package) for a usage error. `TGocciaApplication.Run` catches it, prints `Error: <message>` to stderr, and exits `2` (`EXIT_CODE_USAGE`); binaries with their own argument parser do the same. The option layer already raises it for:

- an option the program does not have, such as `--no-such-option`, and an option without the value it needs, such as `--jobs` at the end of the line or `--allow-import` without a scope;
- a removed flag or config key, with a message naming the replacement (see [Removed flags and keys](../permissions.md#removed-flags-and-keys));
- a value given to a boolean flag, such as `--print=false`;
- an `--allow-*` flag for a capability, or a limit, the binary does not honor;
- a command-line-only key, such as `allow-net`, at the top level of a config file, and a malformed `permissions` block;
- a path argument whose bytes are not UTF-8 or, on Windows, that has an unpaired surrogate, and a working directory whose name is not UTF-8, checked after `--help` ([ADR 0340](../adr/0340-a-file-name-is-utf-8-in-every-locale.md)), and the same for `--module`'s name and the import-map key of `--add`, `--remove` and `--update` ([ADR 0366](../adr/0366-a-module-name-or-import-map-key-argument-is-utf-8-in-every-locale-and.md));
- a config whose permission requests are not trusted (`EGocciaConfigTrustError`, whose message is the whole [untrusted report](../permissions.md#when-trust-is-checked)), `--trust` with no terminal and no `--yes`, and conflicting trust options such as `-P` with `--ignore-config-permissions`.

An application raises it for a combination it cannot run, such as `--host-environment` with `--deterministic`, `-` beside file paths, or a flame graph from a profile without call stacks.

An invalid *value* for an accepted option — a bad unit, an empty or malformed scope, a config flag that is not exactly `true` or `false` (`deterministic` also takes a seed) — is still a `TParseError` and exits `1`.

Any other exception raised out of `Execute` is caught centrally and becomes exit `1`, so a new check of the command line raises `TCLIUsageError` itself.

## Streams

- **A machine-readable output mode owns stdout.** When `--output=json` or another structured mode is active, stdout must contain the envelope and nothing else — no progress markers, no per-test symbols, no summaries. Anything a human would want during such a run goes to stderr or is suppressed. This is why the runners gate reporter output on the output mode rather than only gating the final summary.
- **New diagnostics go to stderr.** The no-argument help, path-not-found errors in the runners, and configuration warnings are all written there.
- **A reader that has gone is no error; any other failed write is one.** `Goccia.ConsoleStreams` decides it for every write of standard output and standard error, on any thread that called `SerializeStandardStreams`. When the program at the other end of the pipe has ended, as `head -1` does, a write counts as done: the command goes on, prints nothing about it and exits with the result of its own work, as Node.js does. This applies where `SIGPIPE` is ignored, and on Windows; at its default, `SIGPIPE` ends the command with `141`. Any other failure, such as a full disk, ends in `Error: cannot write to standard output: No space left on device` on stderr and exit code `1`, even when the write fails only as the program ends. `TGocciaApplication.Run` does that through `StandardStreamsExitCode`; a program with a main block of its own calls it as its last step. A script's console line that cannot be written is dropped instead ([Console streams](../built-ins.md#console-streams)).
- **Existing placement is uneven.** `GocciaRunner` in host mode routes uncaught errors, syntax errors, and invalid option values through the shared error handler, which writes to stdout (usage errors exiting `2` go to stderr); in sandbox mode, whose stdout is the guest's output and the diff, it writes them to stderr — decided from the raw arguments before any option value is parsed, so an invalid value is on stderr too. The runners write their inline errors to stderr. Match the surrounding code when editing an existing path, and prefer stderr for anything new.

## Help output

- `--help` (and `-h` where the shared option set is used) prints to **stdout** and exits `0`. Help that is *requested* is the command's output. Help printed *because* the invocation was wrong is an error, so it goes to stderr with a non-zero exit.
- Help text is generated from the option declarations. Adding an option with `AddFlag`, `AddString`, `AddInteger`, or `AddRepeatable` and giving it a help string is all that is required — there is no second list to update, and option help should not be duplicated in prose.
- A command whose input can come from stdin also gets an `Input:` section describing the pipe form, the `-` escape hatch, and the exit code, so `--help` alone answers "why did this just quit?".
- An option's short name is listed before its long one (`-j, --jobs=<N>`), so the help string does not repeat it. A short option that takes a value accepts it attached (`-j2`, `-j=2`) only when it sets `AllowAttachedShortValue`.
- What GocciaScript keeps about an option beside lwpt's own properties, such as `WritesHostFile`, `NamesHostPath` or `RequiresTrust`, comes from the class helper in `Goccia.CLI.OptionTraits`. `Goccia.CLI.Arguments` holds the one set of parsing rules of every program built on `TGocciaCLIApplication`; `GocciaScriptLoaderBare`, `GocciaTest262Runner`, `GocciaFuzzHarness` and the compliance runners read their own arguments.
- Every option's help string is a sentence fragment in the imperative or descriptive mood, without a trailing period, matching the existing entries.

## Adding a new CLI

1. Derive from `TGocciaCLIApplication` unless there is a concrete reason not to — it supplies option parsing, config discovery, `--help`, logging, the multifile split, and the no-argument rule.
2. Implement `Configure` (declare options), `UsageLine`, and `ExecuteWithPaths`.
3. If the command reads a program from stdin when given no path, override `StdinUsage`. Point users at `GocciaREPL` only where an interactive session is a sensible alternative.
4. Override `HonoredCapabilities` and `HonoredSettings` to declare which capabilities the binary can grant (default: none) and which limits it applies (default: all). The base class hides the rest from `--help`, rejects them on the command line with exit `2`, and ignores or warns about them in config; add the binary to the table in [Permissions — What each binary honors](../permissions.md#what-each-binary-honors). Override `HonorsUnsafeRequests` to return `False` when the binary runs no code, so a config's `unsafe-*` keys are warned about rather than needing trust. Only `GocciaRunner` overrides `HonorsSandboxSection`: the root config's `sandbox` section needs trust there and is warned about everywhere else.
5. Check configs before anything runs: expand file inputs with `ExpandMultifileFiles`, whose `ValidateFileConfigs` pass validates every governing config and checks that its permission requests are trusted (call `ValidateFileConfig` for other inputs, such as stdin or a session's working directory, and `VerifyGoverningConfigs` for an explicit config path), and build engines through `CreateEngine` (or `ResolveEngineCapabilities` and `FileConfigVerdict`), which apply a config's grants only when its verdict accepts them. See [Permissions — Config trust](../permissions.md#config-trust).
6. Add the program's three entries to `lwpt.toml` (`<name>-recorder`, `<name>` and its fault-injection build `<name>-faults`) and add the binary path, with its `PROGRAMS` entry, to `scripts/test-cli/binaries.ts`, and to `APPLICATIONS` there when the broad CLI checks run it.
7. Add CLI behavior coverage under `scripts/test-cli-*.ts`, and list a new script in `scripts/run-cli-checks.ts` with the programs it runs; see [Testing](../testing.md) for which harness owns what.
