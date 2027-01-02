# Errors

*How GocciaScript reports errors to script authors, CLI users, and embedders.*

## Executive Summary

- **Error types** -- `Error`, `TypeError`, `ReferenceError`, `RangeError`, `SyntaxError`, `URIError`, `AggregateError`, `SuppressedError`, plus the uncatchable resource ceilings `TimeoutError` (`--timeout`), `InstructionLimitError` (`--max-instructions`) and `MemoryLimitError` (`--max-memory`)
- **`--max-memory` refuses at the next safe point** -- a full collection that leaves more live than the limit makes the next back edge or call throw a **catchable** `RangeError`, so a script can drop what it holds and go on; eight refusals in a row that free nothing end the run with the **uncatchable** `MemoryLimitError`. An explicit reservation that does not fit, such as an `ArrayBuffer`'s bytes, an array's elements or a built string, is a `RangeError` at once and counts toward the eight, unless it alone is larger than the whole limit. So does text that is kept until the run ends: what a script prints in sandbox mode, with `--output=json` or `compact-json`, and a test file's snapshots. Text that is printed as it comes counts for nothing. A compile whose bytecode alone is larger than the limit ends in the same `RangeError` ([ADR 0455](adr/0455-a-finally-block-has-a-fixed-number-of-copies.md)) ([ADR 0185](adr/0185-g2-refuses-memory-at-the-next-safe-point.md), [ADR 0202](adr/0202-the-memory-limit-counts-keys-and-shapes-and-refuses-sized-allocations-first.md), [ADR 0210](adr/0210-a-refused-reservation-counts-toward-the-memory-limits-end.md))
- **Engine-integrity faults** -- Not an error type at all: an access violation, a failed internal assertion or another engine fault is never turned into a JavaScript error; it unwinds past every `catch` to the host, because a script cannot meaningfully continue on top of one, and the application stops with an `Engine fault:` diagnostic and exit code `70`. See [ADR 0109](adr/0109-engine-integrity-faults-are-uncatchable.md) and [ADR 0201](adr/0201-every-application-stops-on-an-engine-fault.md)
- **Parser and early syntax errors** -- Displayed with source context, a caret at the error's position (a repeated name is reported where it repeats; a few errors report the start of the declaration they are in, such as a duplicate `export default`, which reports its `export` keyword), and optional suggestion text (e.g., "Use 'let' or 'const', or enable --compat-var")
- **Runtime errors** -- Carry `name`, `message`, `stack`, and optional `cause`; catchable with `try`/`catch`/`finally`. A promise left rejected with no handler is reported as an uncaught error and fails the run
- **Sandbox filesystem errors** -- Use real `Error` objects with Node-shaped `code`, `errno`, `path`, `syscall`, and optional `dest` metadata
- **Module loading errors** -- Script-visible failures name only the specifier as written; the expanded host path reaches hosts through the typed exception and human-readable CLI output, never through `error.message` (the JSON envelope's `error.fileName` remains a host-side path, as it is for every error type)
- **JSON output** -- `--output=json` wraps every execution result in a structured envelope with `ok`, `error.type`, `error.message`, `error.line`, and `error.column`. `--output=compact-json` produces the same envelope without the `build`, `memory`, `stdout`, or `stderr` fields, leaving only the normalized `output` array and structured `error` for console output. The same `compact-json` value is recognised by `GocciaTestRunner` (via `--output`) and `GocciaBenchmarkRunner` (via `--format`).
- **`Error.cause`** -- `Error`, the six `NativeError` constructors and `AggregateError` accept an options bag with a `cause` property for error chaining (ES2022+)

## Error Types

GocciaScript supports the standard ECMAScript error constructors plus the resource-ceiling types below. All JavaScript-visible error types inherit from `Error` and work with `instanceof`. `TimeoutError`, `InstructionLimitError`, and `MemoryLimitError` are the CLI's names for a run that `TGocciaEngine` ended with `gaTimeout`, `gaInstructionLimit` or `gaMemoryLimit` ([Embedding — Execution Limits](embedding.md#execution-limits)). None of them is exposed as a JavaScript constructor.

| Type | Thrown when | MDN |
|------|-----------|-----|
| [`Error`](https://developer.mozilla.org/en-US/docs/Web/JavaScript/Reference/Global_Objects/Error) | Generic errors; base class for all error types | [Error](https://developer.mozilla.org/en-US/docs/Web/JavaScript/Reference/Global_Objects/Error) |
| [`TypeError`](https://developer.mozilla.org/en-US/docs/Web/JavaScript/Reference/Global_Objects/TypeError) | Property access on `null`/`undefined`, calling a non-function, reassigning `const`, calling a constructor without `new` | [TypeError](https://developer.mozilla.org/en-US/docs/Web/JavaScript/Reference/Global_Objects/TypeError) |
| [`ReferenceError`](https://developer.mozilla.org/en-US/docs/Web/JavaScript/Reference/Global_Objects/ReferenceError) | Accessing an undeclared variable, using a variable before initialization (TDZ) | [ReferenceError](https://developer.mozilla.org/en-US/docs/Web/JavaScript/Reference/Global_Objects/ReferenceError) |
| [`RangeError`](https://developer.mozilla.org/en-US/docs/Web/JavaScript/Reference/Global_Objects/RangeError) | Invalid array length, negative `ArrayBuffer` size, out-of-range numeric conversions, call stack depth exceeded (`--max-stack`, or the call stack reaching `--max-memory`) | [RangeError](https://developer.mozilla.org/en-US/docs/Web/JavaScript/Reference/Global_Objects/RangeError) |
| [`SyntaxError`](https://developer.mozilla.org/en-US/docs/Web/JavaScript/Reference/Global_Objects/SyntaxError) | Invalid syntax detected by the lexer, parser, or compiler (early errors); also throwable at runtime via `new SyntaxError(...)` | [SyntaxError](https://developer.mozilla.org/en-US/docs/Web/JavaScript/Reference/Global_Objects/SyntaxError) |
| [`URIError`](https://developer.mozilla.org/en-US/docs/Web/JavaScript/Reference/Global_Objects/URIError) | Malformed URI passed to `encodeURI`, `decodeURI`, `encodeURIComponent`, or `decodeURIComponent` | [URIError](https://developer.mozilla.org/en-US/docs/Web/JavaScript/Reference/Global_Objects/URIError) |
| [`AggregateError`](https://developer.mozilla.org/en-US/docs/Web/JavaScript/Reference/Global_Objects/AggregateError) | Multiple errors wrapped together; used by `Promise.any` when all promises reject | [AggregateError](https://developer.mozilla.org/en-US/docs/Web/JavaScript/Reference/Global_Objects/AggregateError) |
| [`SuppressedError`](https://developer.mozilla.org/en-US/docs/Web/JavaScript/Reference/Global_Objects/SuppressedError) | Disposal error during explicit resource management (`using`/`await using`); wraps both the new and suppressed error | [SuppressedError](https://developer.mozilla.org/en-US/docs/Web/JavaScript/Reference/Global_Objects/SuppressedError) |
| `TimeoutError` | The run exceeded the `--timeout` limit, while it compiled or while it ran (CLI only; not a JS-visible constructor) | -- |
| `InstructionLimitError` | Execution exceeded the `--max-instructions` budget (CLI only; not a JS-visible constructor) | -- |
| `MemoryLimitError` | Eight `--max-memory` refusals in a row freed nothing, or one refused the host's parse of a data file before the entry ([Virtual Modules § Limits](virtual-modules.md#limits)): the live heap still exceeds the limit (`Live heap of N bytes exceeds ...`), or a reservation still does not fit under it (`An allocation of N bytes does not fit under ...`). Each refusal before it is a catchable `RangeError` (CLI only; not a JS-visible constructor) | -- |

The last three are resource ceilings rather than in-language errors. Script
`try`/`catch` cannot observe them: they unwind past
every handler to the host, because a ceiling the guest can catch is a ceiling
the guest can ignore in a loop. A `--max-memory` refusal is first an ordinary
catchable `RangeError` (`Allocation failed: GC heap size exceeds the configured
memory limit`), thrown at the next back edge or call after the full collection
that found the heap over the limit; only when the script keeps holding the
memory does the run end with `MemoryLimitError`. An explicit reservation that
cannot fit, such as an `ArrayBuffer`'s bytes, an array's elements or a built
string, throws its `RangeError` at once, with the same suggestion, and counts
toward those eight refusals, so a script that keeps the heap full and keeps
asking ends too, with `An allocation of N bytes does not fit under the memory
limit of M bytes`. A single request larger than the whole limit never counts:
a script can keep asking for one and go on. The count starts again when the
script lets go of something it held; [the row of
refusals](garbage-collector.md#the-row-of-refusals) says what is enough, and
which scripts run on until a time or instruction limit ends them.

The same limits bound what a file's engine parses or evaluates before its
entry, such as a manifest or a globals module, and a limit spent there is
reported with the same type and text at the file that spent it
([Virtual Modules § Limits](virtual-modules.md#limits)).

Another thread stops a run through the handle `TGocciaEngine.CaptureAbortHandle`
returns ([Aborting a Run from Another Thread](embedding.md#aborting-a-run-from-another-thread)):
the run ends past every handler with `gaHostAbort`. A capability audit sink that
cannot record a decision ends the run the same way, and GocciaRunner's JSON
report names that case `EGocciaCapabilityAuditDeliveryError`.

One more class of failure is uncatchable, for a stronger reason and without
appearing in the table at all: an **engine-integrity fault** -- a virtual call
through a collected value, an invalid dereference, a heap whose bookkeeping has
been destroyed. These are engine bugs rather than anything the script did, and
unlike a refused allocation they have no defined continuation, so they unwind
past every `catch` to the host instead of becoming an `Error` object. A refused
allocation is deliberately *not* one of them: it leaves the heap intact, so
catching it and retrying with less remains valid. [ADR
0109](adr/0109-engine-integrity-faults-are-uncatchable.md) records the decision.
Every application stops on one with the `Engine fault:` diagnostic and exit
code `70` ([ADR 0201](adr/0201-every-application-stops-on-an-engine-fault.md),
[CLI conventions](contributing/cli-conventions.md#exit-codes)).
`TGocciaEngine.Run` catches no Pascal exception, so one raised inside the engine
reaches the host as itself, and the process should not resume the engine.

### Inheritance

All error types follow the standard prototype chain:

```javascript
const e = new TypeError("bad type");
e instanceof TypeError; // true
e instanceof Error;     // true
e instanceof RangeError; // false
```

Errors thrown internally by the engine (e.g., property access on `null`) use the same prototype chain as user-constructed errors, so `instanceof` checks work consistently in `catch` blocks.

### Error.isError

GocciaScript implements the ES2026 [`Error.isError`](https://tc39.es/ecma262/#sec-error.iserror) static method, which checks for the internal `[[ErrorData]]` slot (including `DOMException` instances per Web IDL):

```javascript
Error.isError(new TypeError("x")); // true
Error.isError(new DOMException("x", "AbortError")); // true
Error.isError({ message: "fake" }); // false — plain objects are not errors
```

## Parser Error Display

When the parser or compiler encounters invalid syntax (including compile-time early errors such as duplicate class constructors or duplicate `__proto__` fields), it displays a detailed error with source context. The format includes the error name, message, an optional suggestion, file location, the offending source line, and a caret (`^`) at the error's position:

```text
SyntaxError: Expected ";" after variable declaration
  Suggestion: Add a ';' at the end of the statement
  --> script.js:3:13
   1 | const x = 1;
   2 | const y = 2;
   3 | const z = 3 4;
     |             ^
   4 | console.log(z);
```

A duplicate parameter or declared name reports the name where it repeats, the later of the two; a class or function declaration that repeats a name reports the start of that declaration, and a duplicate `export default` its `export` keyword. An enum member whose value is not a Number, String, Symbol or BigInt is reported at the start of its initializer.

An error at a token that spans lines is reported where the token starts, not on the line it ends on. A string with a line continuation or an unescaped U+2028 or U+2029 starts at its opening quote. A template literal with a line break starts at its opening backtick, and the part of it after a `${…}` at the character after that substitution's `}`.

U+2028 and U+2029 end a line wherever they stand, as LF, CR and CR LF do, for an error's position, the line shown under it, the lines `--coverage` prints and the lines a `--multifile` input is split at alike.

A message that quotes a character of the source names the whole character, whatever its length: `new Function("const a = 1 \u{1F600}")` throws `SyntaxError: Unexpected character: 😀`, the whole of U+1F600 rather than the first of the two UTF-16 code units it takes, as it names `©` or `☃`. So do the message for a regular expression's refused modifier flag, `JSON5: invalid character` from `goccia:json5` and a `.json5` or `.jsonc` import, and the JSON parser's `Unexpected character`, `Invalid escape character` and `Invalid hex digit in unicode escape` for every JSON file the engine reads itself, such as `goccia.json`, `package.json`, an import map or `goccia.lock.json` (a `.json` import and `JSON.parse` quote no character). A sandbox shell message that names one character of a command does the same: `$("sort -😀")` fails with `sort: unknown option -😀`, as `unknown option -` does from every command that reads its flags one letter at a time, and as `sed`'s `unknown s flag` and `unsupported sed command` do. An unpaired surrogate, which a printed message cannot carry (it reaches the reader as U+FFFD, see [Runtime Error Display](#runtime-error-display)), is named by its code point: `Unexpected character: U+D83D`. The regular expression a message quotes in full is left as written, as is a whole argument a shell message quotes, such as `head`'s, `tail`'s, `cut`'s, `xargs`'s or `tree`'s `unknown option`; an unpaired surrogate in either still prints as U+FFFD. A JSX error names a non-ASCII character by its code point in hex, so the message stays ASCII: `JSX: Unsupported attribute syntax at "\x1f600"`.

Up to 2 lines of context are shown before and after the error line.

### Suggestions

Some parser errors include a suggestion line that recommends an alternative. GocciaScript keeps certain JavaScript forms off by default. Their errors say "by default", and the suggestion names the recommended alternative and the flag that turns the form on:

```text
SyntaxError: 'var' declarations are not supported by default in GocciaScript
  Suggestion: Use 'let' or 'const', or enable --compat-var
  --> script.js:1:1
   1 | var x = 42;
     | ^
```

Each form's switch and its alternative are in [Language — Compatibility Flags](language.md#compatibility-flags). A source that needs several switches is refused for one at a time: `for (var i = 0; i < 3; i++)` for its `var` first.

Two switches also change how other source is read. The parser then meets no form to name, and the error says what it found instead:

- **A missing `;`** names `--compat-asi` where the switch would put it in, which is only before a token on a later line. `const a = 1 2` has a missing `;` with or without the switch. The error is `Expected ";" after variable declaration (automatic semicolon insertion is off by default)`, or `Expected ";" before this line (…)` where the parser had not come to the end of the statement.
- **What only strict code refuses** names `--compat-non-strict-mode` in a script, such as `010`, `delete x` or a second parameter of the same name: `Strict mode is on by default; --compat-non-strict-mode turns it off`. A module and a class are always strict, so there the error stays as it is. So does the error of a source with another mistake that no switch settles, and the error for `yield` or a `let` with an escape as a name, which the compiler finds after the source is read.

GocciaScript finds both by reading a refused source again with the switch on. It names the switch when that reading gets past the error. The time this takes counts towards `--timeout`.

`arguments` is not refused when the source is read, since the program or its host may define a global of that name. Reading it where nothing defines it is the `ReferenceError` of any such name. In a function that is not an arrow function, its suggestion is rest parameters or `--compat-arguments-object`.

The [Annex B forms](language.md#annex-b-web-browser-legacy-features) name no flag: an HTML-like comment at the start of a line is `Expected expression`, and `escape` a name that is not defined.

#### The switch for a program to read

A tool that runs scripts can offer to turn the switch on without reading the message. An error that names a `--compat-*` flag in this way also carries the switch's name in `goccia.json`, such as `compat-var`:

- `error.feature` in [`--output=json`](json-output.md#error), `null` for any other error;
- `ErrorFeature` in the [result of a Pascal host's run](embedding.md#error-handling), empty for any other error;
- `goccia_error_feature` in the [shared library](build-system.md#shared-library), whose `goccia_config_set_language` takes the name, empty for any other error.

Script does not see it. An error has a name here only when turning that switch on gets the source past it: `with` in a module or in a class has none. Nor has a `SyntaxError` in source that `new Function` compiles, which shows no suggestion either.

See [Language](language.md) for the recommended profile, compatibility paths,
and their rationale.

## Runtime Error Display

When an uncaught runtime error reaches the top level, GocciaScript displays the error with the same source-context format used by parser errors. The stack trace from the error's `stack` property is used to locate the offending line in source:

```text
TypeError: Cannot read properties of undefined (reading 'x')
  Suggestion: check that the value is not null or undefined before accessing properties
  --> script.js:2:21
   1 | const getX = (obj) => {
   2 |   return obj.nested.x;
     |                     ^
   3 | };
   4 | getX({});
```

A failed property read is located at the property whose read failed, where V8 reports it (see [Stack Traces](#stack-traces)).

Runtime errors can carry a suggestion too. Reading or assigning an undeclared name prints `Suggestion: check the spelling or declare the variable with const, let, or var before use`, and the `ReferenceError` is always the realm's own, even when the global `ReferenceError` has been replaced. A `--max-memory` refusal met at a call with at least 1,024 frames on the stack is reported as `RangeError: Maximum call stack size exceeded`, located at that call, as an ordinary stack overflow is.

### Runtime suggestions

A runtime error's suggestion comes from the error itself when the engine attached one (a permission error's grant, a call to a value that is not a function), and otherwise from GocciaRunner's table in `source/app/GocciaRunner.Suggestions.inc`. Each row there names a message template from the catalogue, `Goccia.Error.Messages`, and a suggestion from `Goccia.Error.Suggestions`. A template's `%s`, `%d` and `%x` match any text, and when several templates match a message, the one with the most text besides its placeholders wins: `new Symbol()` gets `Symbol is not a constructor`'s suggestion, not the general `%s is not a constructor` one. The table matches the message text, so an engine or prelude throw site gets a row's suggestion only while it throws the catalogue's text. `scripts/check-runtime-suggestions.ts` fails CI when a row's message is no longer thrown: no engine source names its constant, and no engine source or prelude script holds its text in string literals ([ADR 0231](adr/0231-runtime-suggestions-name-catalogue-constants.md)).

Stdin input uses `<stdin>` as the filename and retains full source context for error display. If source context is not available (e.g., errors originating inside native function callbacks without a JavaScript source location), GocciaScript falls back to displaying the stack trace string.

An error's name, message and suggestion are written as console output is: each unpaired surrogate becomes U+FFFD, and a surrogate pair is the one character it encodes. That holds for the text report, the `--output=json` envelope's `error.type` and `error.message`, a `runScript` child's `error` and `stderr`, and the test runner's reports, including a suite error such as an uncaught exception from a queued job. The text report is then written as console output is. On Linux and macOS that is the locale's code page: under a UTF-8 locale U+FFFD is `EF BF BD`, and under a single-byte code page such as the `C` locale's ASCII it is `?`, as any other character the code page lacks is. On Windows it is UTF-8, or UTF-16 to a console. The `--output=json` envelope and the test runner's JSON output and report files are UTF-8 under every locale, so they keep every character ([JSON Output](json-output.md)).

### Unhandled promise rejections

A promise that is still rejected with no handler once the run has nothing left to do is an uncaught error (ES2026 §27.2.1.9 HostPromiseRejectionTracker). `GocciaRunner` prints the reason in the format above and exits 1, so `Promise.reject(new Error("x"));` and an un-awaited `async` call that throws both fail the run; with `--output=json` the reason is the envelope's `error`. A handler that arrives before the queue drains (a `.catch` attached from a later job, an `await`, a combinator such as `Promise.all`) cancels the report. When several promises are left, the first one rejected is reported; a rejected top-level `await` is an uncaught throw of its own and is reported ahead of them. A `runScript` child that leaves one fails with `failureKind: "script-error"`, the [test runner](testing-api.md#async-tests-promises) fails the test, hook, or file that left it, and the REPL reports it and keeps the session. Embedders choose with `TGocciaEngine.FailOnUnhandledRejection`, off by default ([Embedding](embedding.md#error-handling)); [ADR 0124](adr/0124-unhandled-rejections-fail-the-run.md) records the decision.

Before that, such a promise fires a cancelable `unhandledrejection` event at the global object, and an `unhandledrejection` listener that calls `preventDefault()`, or an `onunhandledrejection` handler that returns `false`, handles it: the run passes ([The global object's promise rejection events](built-ins-fetch.md#the-global-objects-promise-rejection-events), [ADR 0282](adr/0282-global-object-fires-promise-rejection-events.md)). `GocciaScriptLoaderBare` has no global events, so there nothing cancels the report.

### Timer callbacks

A timer callback that throws is an uncaught error, as a throwing `queueMicrotask` callback is, and as Node treats an exception that reaches its event loop. It is never delivered to a frame that was awaiting, so no `try` in the script catches it. The run fails with it, located where it was thrown, and the work still pending goes with the run, so no later timer fires. `GocciaRunner`, which has timer globals only with [`--virtual-timers`](virtual-timers.md) but always runs `AbortSignal.timeout`'s abort on the timer queue, prints it in the format above and exits 1; with `--output=json` it is the envelope's `error`. The REPL reports it as it reports a line that throws and keeps the session. An embedder's `Run` returns it as the run's error. Under the [test runner](testing-api.md#without-fake-timers) it fails the test or hook that scheduled the timer instead, or the file when the timer was scheduled while the file loaded, outlived its `beforeAll` hook or runs after the report. [ADR 0214](adr/0214-a-timer-callbacks-exception-outside-a-test-runner-fails-the-run.md) records the decision.

Before it becomes the run's uncaught error, such an exception, like an event listener's and `reportError`'s, is reported to the global object's `error` event, and an `error` listener that calls `preventDefault()` handles it: the run goes on ([The global object's error event](built-ins-fetch.md#the-global-objects-error-event), [ADR 0260](adr/0260-global-object-is-an-eventtarget-and-reports-exceptions.md)). `GocciaScriptLoaderBare` has no global events, so there it is uncaught at once.

### The timer limit

No time passes between the virtual timers of a run (a host that [runs the engine in steps](running-in-steps.md) has real ones, without this limit), so timers that keep starting timers would never let a run end. A run may therefore fire 10,000 of the timers started, or repeated by an interval, since its first timer fired. When another one is due, the run fails with an uncaught error, and the work still pending goes with it:

```text
Error: Timer limit reached: 10000 timers started or repeated since the run's first timer fired have run, and another is due. No real time passes between timers, so timers that keep starting timers would never let the run end
```

The timers that already waited when the first one fired cost nothing, however many there are. Each run on an engine has the whole budget, so a REPL's next line and an embedder's next `Run` do. A file's benchmarks count as one run. Clear an interval, or end a chain, once its work is done: with [`--virtual-timers`](virtual-timers.md) an interval keeps the run going, so one that is never cleared ends it here. [Without fake timers](testing-api.md#without-fake-timers) says what the limit means for a test, and [ADR 0347](adr/0347-a-run-fires-at-most-10-000-of-the-virtual-timers-started-since-its-first.md) records the decision.

## Error Properties

Every error object has the following properties:

| Property | Type | Description |
|----------|------|-------------|
| `name` | `string` | Error type name (e.g., `"TypeError"`, `"RangeError"`) |
| `message` | `string` | Human-readable error description |
| `stack` | `string` | Formatted stack trace (see [Stack Traces](#stack-traces)) |
| `cause` | any | Optional; present only when constructed with `{ cause }` option (see [Error.cause](#errorcause)) |

`AggregateError` adds:

| Property | Type | Description |
|----------|------|-------------|
| `errors` | `Array` | An array of the values yielded by the iterable passed to the constructor |

`SuppressedError` adds:

| Property | Type | Description |
|----------|------|-------------|
| `error` | any | The error that triggered the suppression |
| `suppressed` | any | The original error that was suppressed |

### Sandbox filesystem errors

The sandbox-mode `fs` module converts virtual filesystem failures into
real JavaScript `Error` objects. Synchronous methods throw the error and
`fs.promises` methods reject with the same shape. Callback methods pass the
same error as their only callback argument, except `fs.exists`, which converts
filesystem failures to `false`.

In addition to the standard error properties, sandbox filesystem errors have:

| Property | Type | Description |
|----------|------|-------------|
| `code` | `string` | Portable error code such as `"ENOENT"` |
| `errno` | `number` | Negative, target-appropriate libuv-style error number |
| `path` | `string` | Original source path passed to the `fs` method |
| `syscall` | `string` | Stable sandbox operation name, such as `"readFile"` or `"rename"` |
| `dest` | `string` | Original destination path; present only for `rename` and `copyFile` |

The sandbox operation name is independent of the API form: for example,
`readFileSync`, `fs.promises.readFile`, and callback `readFile` failures all
report `syscall === "readFile"`. This identifies the virtual operation rather
than claiming that the sandbox performed an operating-system call.

| Virtual filesystem failure | `code` | Message description |
|----------------------------|--------|---------------------|
| Invalid path | `EINVAL` | `invalid argument` |
| New name or path over its [longest length](built-ins.md#sandbox-modules) | `ENAMETOOLONG` | `name too long` |
| Path not found | `ENOENT` | `no such file or directory` |
| Path already exists | `EEXIST` | `file already exists` |
| Path goes through a file, as `/file.txt/child` does, or a directory operation targets a file | `ENOTDIR` | `not a directory` |
| File operation targets a directory, `rename` of a file and `copyFile` onto one included | `EISDIR` | `illegal operation on a directory` |
| `rm` of a directory without `recursive` | `ERR_FS_EISDIR` | `path is a directory` |
| Directory is not empty | `ENOTEMPTY` | `directory not empty` |
| File or directory is open, or `rename` is given the root or a path that ends in `.` or `..` | `EBUSY` | `resource busy or locked` |
| Sandbox quota of bytes, or of files and directories, exceeded. The write changes nothing, but a redirection of the shell's (`>`, `>>`) has opened its file before | `ENOSPC` | `no space left on device` |
| Write to a path the embedder marked read-only ([ADR 0144](adr/0144-read-only-paths-are-enforced-by-the-virtual-filesystem.md)) | `EROFS` | `read-only file system` |
| Unexpected unclassified filesystem failure (internal fallback) | `EIO` | `i/o error` |

Messages follow Node's system-error wording:

```text
ENOENT: no such file or directory, readFile '/missing.txt'
ENOENT: no such file or directory, rename '/missing.txt' -> '/destination.txt'
```

`code` is the portable field to branch on. Numeric `errno` follows libuv's
target convention, so its value can differ between operating systems.

### Module loading errors

When a static or dynamic `import` fails against the host filesystem, the
script-visible error message names **only the specifier as the import statement
wrote it**:

```javascript
try {
  await import("./missing.js");
} catch (error) {
  error.message; // 'Module not found: "./missing.js"'
}
```

The expanded host filesystem address is deliberately absent. Script code —
including untrusted guest code — must not be able to map the host directory
layout by importing probe specifiers, so no module-loading failure message
reaching a JavaScript error object contains an expanded path, an applied alias
replacement, or the importing file's base directory. This covers the whole load
path, not resolution alone:

| Failure | Script-visible message |
|---------|------------------------|
| Specifier does not resolve | `Module not found: "./missing.js"` |
| `import.source` of a non-script module | `Module source is not available for "./data.json"` |
| JSON module fails to parse, with or without `with { type: "json" }` | `Failed to parse JSON module "./data.json": <parse detail>` |
| JSON5, YAML, TOML, CSV, TSV or JSONL module fails to parse | `Failed to parse TOML module "./config.toml": <parse detail>` |
| YAML module has no document | `YAML module "./empty.yaml" must contain at least one top-level document.` |
| Named import of a missing export | `Module "./dep.js" has no export named "nope"` |

A cached module that changed on disk is reloaded through the request that
reached it, so a reload that fails names that request's specifier too.

A data file the host loads for a script, given to `--globals` or `--modules` or
named by a config, fails before the entry runs and ends that entry's run, so no
script sees its message. The message names the file by its path:
`Failed to parse the globals file "config.toml": <parse detail>`, and for a
manifest `Failed to parse the module manifest "/work/modules.json": …`.

See [ADR 0108 — Specifier-only module resolution errors](adr/0108-specifier-only-module-resolution-errors.md).

Hosts keep the resolution diagnostic on the **human-readable** output path. The
resolver raises the typed Pascal exception `EModuleNotFound`
(`Goccia.ModuleResolver`), whose read-only `ResolvedCandidatePath` property
carries the expanded candidate; the module loader forwards it on
`TGocciaModuleResolutionError` (`Goccia.Modules.Resolver`), and the CLI
reporters render it through `FormatHostErrorDiagnostic` as its own line:

```text
RuntimeError: Module not found: "./missing.js"
  --> entry.js:2:1
  Resolved to: /home/user/project/missing.js
```

The `-->` line names the importing file at the import declaration that asked
for the module, as its other errors name it: the entry, here a Script, by the
name it was run under, which a host may make absolute, a bytecode Script by its
bytecode file's path with its source's extension, and an imported module by its
real path
([ADR 0217](adr/0217-stack-traces-and-diagnostics-name-a-module-by-its-real-path.md)).

A failed `import()` that nothing catches is located at the `import()` call, with
a code frame:

```text
Error: Module not found: "./nope.js"
  --> main.js:2:9
   1 | const load = async () => {
   2 |   await import("./nope.js");
     |         ^
   3 | };
   4 | load();
```

Both locations come from the call site the engine enters while the load
runs, the one a `PermissionDenied` from the same load reports. `--output=json`
reports the same `line` and `column`.

`--output=json` and `--output=compact-json` do **not** carry it. The JSON
envelope's `error` object is the documented set of `type`, `message`, `line`,
`column`, `fileName`, and `feature`, and its `message` is the same sanitized text script
sees. Embedders that need the candidate path should catch `EModuleNotFound` or
`TGocciaModuleResolutionError` directly rather than parse CLI JSON. The other
two message shapes above carry no structured host counterpart at all — the
expanded path survives only in the error's `FileName` field, which stays
host-side: the `-->` line of human-readable output and the envelope's
`error.fileName`, never `error.message`.

Two resolution messages are unaffected because they never carried a host path:
a bare specifier reports `Cannot resolve bare module specifier "lodash". Imports
must start with "./" or "../"`, and a runtime configured without a resolver
reports `No module resolver configured and cannot resolve "./missing.js"`.

**Sandbox modules are exempt.** Sandbox mode resolves against a virtual
filesystem the guest already owns and can enumerate, so its resolution failures
keep the `(resolved to "...")` and `(alias resolved to "...")` detail — those
paths are guest namespace, not host namespace.

#### No content provider configured

An engine without a module content provider (`TGocciaEngine.Bare`, which
`GocciaScriptLoaderBare` runs) refuses every module load it is asked to
*retrieve*. The refusal is a JavaScript error rather than a Pascal exception:
`import()` rejects with it and source can catch it, and a static import — which
no `try`/`catch` in the importing module can wrap — fails the run with the same
error value.
Modules the embedder registers on the engine, [native](embedding.md#native-modules)
or [provided](embedding.md#provided-modules), are not retrieved through it and
still load.

Loading a module is resolution followed by retrieval, and only retrieval reaches
the provider. A specifier the resolver rejects fails first, and that is a
different failure carrying no `code` — with the default resolver, which resolves
against the host filesystem, `import "./dep.js"` where `dep.js` does not exist
fails there. `import()` rejects with a plain `Error` reading
`Module not found: "./dep.js"`, and a static import fails the run with it:
`TGocciaRunResult.ErrorResolvedPath` gives the host the path the resolution tried,
or the address for a relative import in a virtual module.
Resolution messages name only the specifier as written (see above), matching
the refusal below.

In addition to the standard error properties, the refusal carries:

| Property | Type | Description |
|----------|------|-------------|
| `code` | `string` | `"ERR_MODULE_LOADING_UNSUPPORTED"` |

```javascript
try {
  await import("./dep.js");  // resolves, no provider installed
} catch (error) {
  error instanceof Error;  // true
  error.name;              // "Error"
  error.code;              // "ERR_MODULE_LOADING_UNSUPPORTED"
  error.message;           // "Cannot load module: no module content provider is configured"
  error.path;              // undefined — see below
}
```

There is deliberately no `path`, and the message names no module address. The
only address available where the refusal is raised is the *resolved* one, which
the default resolver expands into an absolute host filesystem path, and an
engine with no provider is exactly the configuration an embedder runs untrusted
source in — an enumerable own property would carry that host detail into
`JSON.stringify(error)` and object spread. Nothing is lost: while no provider is
installed the refusal is unconditional for every module, so acting on it never
depends on which one was asked for. Contrast
[sandbox filesystem errors](#sandbox-filesystem-errors), whose `path` is a
sandbox VFS address the guest itself named.

The error type is a plain `Error` rather than a `TypeError`. ECMA-262
`HostLoadImportedModule` requires a throw completion but mandates no type, and
for this case — an engine with no loader at all — V8, JavaScriptCore, and
SpiderMonkey all report a plain `Error`; `TypeError` is the convention for a
*configured* loader that tried and failed. Because the constructor cannot
separate the two, `code` is the field to branch on: a provider that is
configured and cannot produce a module reports its own failure and never
`ERR_MODULE_LOADING_UNSUPPORTED`. See
[ADR 0106](adr/0106-sandbox-hardening-scope.md) for the full rationale, and
[Embedding](embedding.md#custom-content-provider) for how to install a
provider.

### Stack Traces

<!-- search: line number and column of an error, where an error happened -->
The `stack` property contains a V8-style formatted string with the error header followed by `at` frames. Each frame shows the function name (or `<anonymous>`), the file path, and the line and column number. Frames are listed from innermost (most recent) to outermost. A module imported through a symlink is named by its real file, as its `import.meta.url` is; the entry keeps the name it was run under ([ADR 0217](adr/0217-stack-traces-and-diagnostics-name-a-module-by-its-real-path.md)).

```javascript
const inner = (obj) => {
  return obj.x;
};
const middle = (obj) => {
  inner(obj);
};
const outer = () => {
  middle(null);
};
try {
  outer();
} catch (e) {
  console.log(e.stack);
}
```

This prints:

```text
TypeError: Cannot read properties of null (reading 'x')
    at inner (script.js:2:14)
    at middle (script.js:5:3)
    at outer (script.js:8:3)
    at <module> (script.js:11:3)
```

The first frame is where the error happened. Every other frame is at the call that frame is making: `middle` at its call to `inner` on line 5, and `<module>`, the script's top level, at its call to `outer`. Node prints the same positions; it names the top-level frame `Object.<anonymous>`.

Positions follow V8's rules:

| Construct | Located at | Example |
|-----------|-----------|---------|
| A call whose `(` follows an identifier | That identifier: the callee, or the property name of a member callee | `inner(obj)` at `inner`, `list.map(f)` at `map`, `super()` at `super` |
| Any other call | Its `(` | `obj["m"]()`, `(f)()`, `f()()`, `f?.()`, `promise.catch(f)`, `this.#m()` |
| `new` | The `new` keyword | `new ns.Widget()` at `new` |
| A tagged template | The template | ``tag`text` `` at the backtick |
| A failed property read | The property name, or the `[` of a computed read | `obj.x` at `x`, `obj["x"]` at `[` |

V8 decides a call's position by the token before its `(`, so a reserved-word property name such as `catch`, `default` or `delete`, and a private name, leave the call at its `(`. The same position is what an audit event and a `PermissionDenied` error report for the call.

A trace lists at most 100 frames, the innermost ones. A deeper stack ends with one `... N more frames` line, indented like the `at` lines (`... 1 more frame` for one), so a stack-overflow `RangeError` still shows where the recursion is: at the default bound of 200,000 frames, `const f = () => { f(); }; f();` gives the header, 100 `at f` lines and `... 199901 more frames`, and with `--max-stack=2200` `... 2101 more frames`. Frames past the limit are only counted, neither named nor located. The limit applies to every error that captures a stack and is fixed (`STACK_TRACE_FRAME_LIMIT`, used by `StackFramesText` in `Goccia.VM`); GocciaScript has no `Error.stackTraceLimit`, which is a V8 extension. JavaScriptCore's default `Error.stackTraceLimit` is also 100, SpiderMonkey keeps 128 frames and V8 10.

### Hidden paths

`--hide-paths` (or `"hide-paths": true` in a config) keeps host file paths out of diagnostics, for a deployed or shared run whose error output should not show the host's directories. It is off by default and works for any run. A file inside the root is shown by its path relative to the root, with `/` separators on every platform; any other file is shown as `<external>/<its file name>`:

```text
Error: s
    at stack (src/lib.mjs:1:28)
    at where (<external>/other.mjs:1:28)
    at <module> (main.mjs:3:13)
```

The root is the directory of the root config, the one `--config` names or the one found from the entry, or the working directory when there is none; a nested config that governs a file does not move it. Whether a file's paths are hidden resolves as every option does ([Build System](build-system.md#configuration-file-gocciajson)): `--hide-paths` on the command line, then the `"hide-paths"` of the config nearest the file, then the root config's. So a nested config's `"hide-paths": false` turns the option off for the files it governs, and its `true` turns it on for them, still relative to the root. A test runner given several files and no `--config` has no root config, and each file follows its nearest config. A line that belongs to no single file (a config's warning, `Path not found`, a bundler collision between two inputs) follows the command line and the root config; the test runner's `Failed Tests:` summary repeats each file's failure lines as that file shows them. A path spelled through a link, such as macOS's `/var` for `/private/var`, counts as inside the root when its real path is inside the root's real path; the root itself, when a line names it as a directory, is shown as `.`.

It covers every line a run prints that names a host file:

- stack traces (the `stack` a script reads and the frames printed from it), the uncaught error's `-->` location and its `Resolved to:` line, parse warnings, and parse and link errors, for the entry and for imported modules;
- error messages and warnings that name a host file (`Cannot find module '<path>'`, a data module's parse error, a snapshot file the test runner cannot write), an absolute import specifier in a `PermissionDenied` or `Module not found` message, and a permission error's `Suggestion:` line, which names the path a grant would cover (`--allow-read=<external>/ext`, `--allow-read=src`);
- the lines that name an input or an output: GocciaRunner's `Running script` line, the test runner's `[n/m]` progress lines, the bundler's `Compiling:` and `Compiled to` lines, the `Source map written to` line, `Path not found`, and the error for an input that cannot be read;
- the JSON reports' file names (`--output=json`'s `error.fileName` and `files[].fileName`, the test runner's per-file `fileName` and the file named in its `failedTests`, and the file the benchmark runner's reports name in every format).

The code frame is still read from the real file. A name that is not a host file, such as `<stdin>` or a virtual module's address, is shown as it is.

What the program computes for itself is unchanged: `import.meta.url`, `import.meta.resolve()`, and a relative import specifier as the source wrote it, which a `PermissionDenied` message quotes. The report files an operator asks for are unchanged too: the audit log and coverage and profile reports, as is the path stored in a `.gbc` header. So are errors in the configuration itself, which stop the run (an invalid config value, a missing `extends` target or import map, configs whose permissions are not trusted), and commands that are not a script run, such as `--trust` and `--install`. Sandbox mode already shows only virtual paths, so the option changes only one line there: the host file of a `--modules` manifest that spent a limit before the root's entry, which it shows relative to the working directory ([ADR 0225](adr/0225-hidden-paths-show-files-relative-to-the-config.md), [ADR 0228](adr/0228-hidden-paths-cover-every-line-and-hold-for-the-run.md), [ADR 0229](adr/0229-hidden-paths-resolve-per-file.md)).

## Error.cause

Most error constructors accept an options object with a `cause` property, following [ES2022 Error Cause](https://developer.mozilla.org/en-US/docs/Web/JavaScript/Reference/Global_Objects/Error/cause). The options argument position varies by constructor: second for `Error`, `EvalError`, `TypeError`, `RangeError`, `ReferenceError`, `SyntaxError`, and `URIError`; third for `AggregateError` (`new AggregateError(errors, message, options)`). `SuppressedError` (`new SuppressedError(error, suppressed, message)`) and `DOMException` (`new DOMException(message, name)`) take no options argument.

```javascript
const original = new Error("disk full");
const wrapped = new Error("save failed", { cause: original });

wrapped.message;        // "save failed"
wrapped.cause.message;  // "disk full"
```

Error cause chaining works across error types:

```javascript
const root = new RangeError("out of bounds");
const mid = new TypeError("invalid type", { cause: root });
const top = new Error("operation failed", { cause: mid });

top.cause.cause.message; // "out of bounds"
```

The `cause` property:

- Can be any value (string, number, object, another error, `null`, `undefined`)
- Is writable and configurable but **not enumerable**
- Is only present when the options object has a `cause` property (not present by default)
- Works with all error types: `Error`, `TypeError`, `RangeError`, `ReferenceError`, `SyntaxError`, `URIError`, `AggregateError`, and `SuppressedError`

## try / catch / finally

Error handling follows standard ECMAScript semantics. See [Language](language.md) for the full syntax reference.

### Basic try/catch

```javascript
try {
  const x = null;
  x.property; // throws TypeError
} catch (e) {
  console.log(e.name);    // "TypeError"
  console.log(e.message); // "Cannot read properties of null (reading 'property')"
}
```

### Optional catch binding

The catch parameter can be omitted (ES2019+):

```javascript
try {
  riskyOperation();
} catch {
  console.log("something went wrong");
}
```

### finally

The `finally` block always runs, whether or not an error was thrown:

```javascript
try {
  return computeResult();
} finally {
  cleanup(); // runs even when try returns
}
```

Per the spec, if `finally` contains a `return`, `throw`, or `break`, it overrides the try/catch result.

### Throwing any value

GocciaScript allows throwing any value, not just error objects:

```javascript
try {
  throw "string error";
} catch (e) {
  console.log(e); // "string error"
}

try {
  throw 42;
} catch (e) {
  console.log(e); // 42
}
```

### Type-checking caught errors

Use `instanceof` to differentiate error types in a catch block:

```javascript
try {
  someOperation();
} catch (e) {
  if (e instanceof TypeError) {
    console.log("type error:", e.message);
  } else if (e instanceof RangeError) {
    console.log("range error:", e.message);
  } else {
    throw e; // rethrow unknown errors
  }
}
```

## SuppressedError and Explicit Resource Management

When using `using` or `await using` declarations for [explicit resource management](https://developer.mozilla.org/en-US/docs/Web/JavaScript/Reference/Statements/using), if both the block body and a resource's `[Symbol.dispose]()` method throw, the runtime wraps both errors in a `SuppressedError`:

```javascript
let caught;
try {
  using resource = {
    [Symbol.dispose]() { throw new Error("disposal failed"); }
  };
  throw new Error("block failed");
} catch (e) {
  caught = e;
}

caught instanceof SuppressedError; // true
caught.error.message;              // "disposal failed"
caught.suppressed.message;         // "block failed"
```

If multiple disposals fail, errors are chained: each new disposal error wraps the previous `SuppressedError` as its `suppressed` property.

`SuppressedError` can also be constructed directly:

```javascript
const err = new SuppressedError(
  new Error("new"),       // error
  new Error("old"),       // suppressed
  "An error was suppressed" // message (optional)
);
err.name;       // "SuppressedError"
err.error;      // Error: new
err.suppressed; // Error: old
err.message;    // "An error was suppressed"
```

## JSON Output Format

`--output=json` and `--output=compact-json` wrap every run in a structured JSON envelope; its fields, including how an error and a timeout are reported, are described in [JSON Output](json-output.md).

## Embedding

For Pascal-side error handling when embedding GocciaScript in FreePascal applications, see [Embedding the Engine](embedding.md#error-handling). `TGocciaEngine.Run` reports a syntax error, an uncaught `throw` and a spent limit in its `TGocciaRunResult` (`Ok`, `Compiled`, `Aborted`, `ErrorName`, `ErrorText`, the location and the suggestion) instead of raising a Pascal exception.

## Related Documents

- [Language](language.md) -- Implemented features, recommended defaults, compatibility paths, and rationale
- [Built-in Objects](built-ins.md) -- Error constructors and API reference
- [Embedding the Engine](embedding.md) -- Pascal-side error handling for embedders
- [Testing](testing.md) -- Writing tests that assert on error behavior
- [JSON Output](json-output.md) -- The `--output=json` envelope and its `error` object
