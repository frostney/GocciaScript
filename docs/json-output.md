# JSON Output

*The `--output=json` and `--output=compact-json` envelopes: their success and error shapes, and how a timeout is reported.*

## Executive Summary

- **Envelope**: every run is wrapped in one JSON object with its result, timing, memory, output and, on failure, the `error`.
- **Errors**: `error` carries the type, message, file, line and column of the thrown value; see [Errors](errors.md) for how they are displayed.
- **Compact form**: `--output=compact-json` prints the same envelope without the `build`, `memory`, `stdout` and `stderr` fields.
- **Encoding**: the envelope is UTF-8 whatever the locale, so a JSON reader gets every character under `LC_ALL=C` or an ISO-8859-1 locale too.

## Overview

When running with `--output=json`, GocciaScript wraps every execution result in a structured JSON envelope. This is useful for programmatic consumers and embedding scenarios.

The envelope is written as UTF-8 under every locale, as JSON exchanged between programs is ([RFC 8259, section 8.1](https://www.rfc-editor.org/rfc/rfc8259#section-8.1)). Captured console lines (`output`, `stdout`, `stderr`) and the error's fields hold the text the console prints, so each unpaired surrogate in them is U+FFFD; a script's `result` and a `--diff=json` path keep every code unit, an unpaired surrogate as a `\uD800`-style escape. The other reports the programs write for a program to read are UTF-8 under every locale too: `--sandbox --diff=json` on standard output, `GocciaBenchmarkRunner`'s `json`, `compact-json` and `csv` formats on standard output, and every report file (`--output=<file>`, `--coverage-output`, `--profile-output`, `--source-map`, `--diff-file`, `--log`, `--audit-log`). Console text, such as a script's `console.log` lines without `--output=json`, the unified diff and the programs' own report lines, is written in the locale's code page ([AnsiString RTL Calls and the Process Code Page](contributing/tooling.md#ansistring-rtl-calls-and-the-process-code-page)).

Parse warnings (such as the JSX-in-`.js` notice) are not printed in these modes, for the entry file or for any module it imports, so they never come ahead of the envelope. An embedder decides the same for itself: `TGocciaEngine` prints no warning, and hands the entry's parse warnings to its `OnWarning` handler and an imported module's to its `OnModuleWarning` handler, so a host that prints to the same stream as its report leaves them unset or holds the warnings back.

The `memory` block has two different scopes:

- `memory.gc` reports the engine's collected heap (`TGocciaEngine.Memory`): `liveBytes` are the heap's bytes, garbage included until a collection frees it, and `limitBytes` the heap ceiling. Shapes, bytecode, atoms and other memory outside the collected heap are not counted. `allocatedDuringRunBytes` is cumulative allocation churn during the measured run, so it can be much larger than `liveBytes`. The engine does not count objects, so `startObjectCount`, `endObjectCount` and `collectedObjects` are 0.
- `memory.heap` reports coarse FreePascal process heap-manager counters from `GetHeapStatus`. These are allocator diagnostics, not JavaScript heap size. For single-file and per-file reports, the baseline is sampled after `TGocciaEngine.Create` (the same span as `memory.gc`, excluding engine startup reservations; [ADR 0253](adr/0253-runner-heap-stats-and-playground-run-figures-measure-the-script.md)). `deltaFreeBytes` may be negative when the process heap has less reusable free space at the end of the run.

Each file runs on an engine of its own, freed when the file is done. For a run of several files, the top-level `memory.gc` block sums the files' allocations and collections. Run one after another, its peak is the largest file's and its live bytes the last file's; run in parallel, the live bytes add up and the peak is the sum of the largest peaks, as many as there are workers. Per-file `files[].memory` is populated only for a parallel run.

### Success

```json
{
  "ok": true,
  "build": {
    "version": "0.1.0-dev",
    "date": "2026-04-27",
    "commit": "abc1234",
    "os": "darwin",
    "arch": "aarch64"
  },
  "stdout": "hello\n",
  "stderr": "",
  "output": ["hello"],
  "error": null,
  "timing": {
    "lex_ns": 0,
    "parse_ns": 0,
    "compile_ns": 1700000,
    "exec_ns": 3100000,
    "total_ns": 4800000
  },
  "memory": {
    "gc": {
      "liveBytes": 2048,
      "startLiveBytes": 0,
      "endLiveBytes": 2048,
      "peakLiveBytes": 4096,
      "deltaLiveBytes": 2048,
      "allocatedDuringRunBytes": 4096,
      "limitBytes": 536870912,
      "startObjectCount": 0,
      "endObjectCount": 0,
      "collections": 0,
      "collectedObjects": 0
    },
    "heap": {
      "startAllocatedBytes": 16384,
      "endAllocatedBytes": 32768,
      "deltaAllocatedBytes": 16384,
      "startFreeBytes": 8192,
      "endFreeBytes": 4096,
      "deltaFreeBytes": -4096
    }
  },
  "workers": { "used": 1, "available": 1, "parallel": false },
  "files": [
    {
      "fileName": "script.js",
      "ok": true,
      "stdout": "hello\n",
      "stderr": "",
      "output": ["hello"],
      "error": null,
      "timing": {
        "lex_ns": 0,
        "parse_ns": 0,
        "compile_ns": 1700000,
        "exec_ns": 3100000,
        "total_ns": 4800000
      },
      "memory": null,
      "result": 42
    }
  ]
}
```

### Error

```json
{
  "ok": false,
  "build": {
    "version": "0.1.0-dev",
    "date": "2026-04-27",
    "commit": "abc1234",
    "os": "darwin",
    "arch": "aarch64"
  },
  "stdout": "",
  "stderr": "",
  "output": [],
  "error": {
    "type": "TypeError",
    "message": "Cannot read properties of null (reading 'x')",
    "line": 2,
    "column": 13,
    "fileName": "script.js",
    "feature": null
  },
  "timing": {
    "lex_ns": 0,
    "parse_ns": 0,
    "compile_ns": 0,
    "exec_ns": 1800000,
    "total_ns": 1800000
  },
  "memory": { "gc": { "liveBytes": 2048 }, "heap": { "endAllocatedBytes": 32768 } },
  "workers": { "used": 1, "available": 1, "parallel": false },
  "files": [
    {
      "fileName": "script.js",
      "ok": false,
      "stdout": "",
      "stderr": "",
      "output": [],
      "error": {
        "type": "TypeError",
        "message": "Cannot read properties of null (reading 'x')",
        "line": 2,
        "column": 13,
        "fileName": "script.js",
        "feature": null
      },
      "timing": {
        "lex_ns": 0,
        "parse_ns": 0,
        "compile_ns": 0,
        "exec_ns": 1800000,
        "total_ns": 1800000
      },
      "memory": null,
      "result": null
    }
  ]
}
```

| Field | Type | Description |
|-------|------|-------------|
| `ok` | `boolean` | `true` for success, `false` for error |
| `build` | `object` | Build identity, including `version`, `date`, `commit`, `os`, and `arch` |
| `stdout` | `string` | Unformatted stdout-oriented console output; present even when empty |
| `stderr` | `string` | Unformatted stderr-oriented console output; present even when empty |
| `output` | `string[]` | Formatted console output split into lines: one element per line, empty lines included. With `--silent` it, `stdout` and `stderr` are empty |
| `error` | `object \| null` | First failed file's error details, or `null` when the run succeeds. `GocciaTestRunner` reserves top-level `error` for snapshot finalization failures |
| `error.type` | `string` | Error type name (`"TypeError"`, `"SyntaxError"`, `"TimeoutError"`, `"MemoryLimitError"`, etc.). For a thrown value without a string `name` data property (including values that are not errors), `"Error"`. An error the runtime made with a recorded name and message, as it makes every `DOMException` (whose `name` and `message` are getters on its prototype), has that name instead (`"AbortError"`), unless the script gave it a string `name` data property of its own ([Reports, workers and the audit log](engine/README.md#reports-workers-and-the-audit-log)) |
| `error.message` | `string` | Error message text. For a thrown value that is not an error (no string `name` or `message` data property), the text the plain output prints for that value (such as `"plain"`, `"42"`, or `"[object Object]"`). A thrown value with a string `name` and no string `message` (a class, `{ name: "X" }`) has that name as `error.type`, or `"Error"` when the name is empty (an arrow function), and an empty `error.message`. A `DOMException` has the message it was made with, as it has its name |
| `error.line` | `number \| null` | Source line number (1-based), or `null` if unavailable. For a parse or early compile error, where the error is (a repeated name is reported where it repeats; a few errors report the start of the declaration they are in, such as the `export` keyword of a duplicate `export default`). For a thrown error, where the engine recorded the error was created, the location the human-readable `-->` line shows. A thrown value that is not an engine-created error has no location |
| `error.column` | `number \| null` | Source column number (1-based), or `null` if unavailable, as for `error.line` |
| `error.fileName` | `string \| null` | Source file path, or `null` if unavailable. For a thrown error with a recorded location, the file that location is in, which can be a module the input imported. Under `--hide-paths`, relative to the root or `<external>/<name>` ([Errors — Hidden paths](errors.md#hidden-paths)) |
| `error.feature` | `string \| null` | For a form that is off by default, the switch that turns it on, by its name in `goccia.json` (`"compat-var"`), or `null` for any other error ([Errors — Suggestions](errors.md#suggestions)) |
| `timing` | `object` | Cumulative phase-level timings in nanoseconds (`*_ns`). The engine lexes, parses and compiles in one step, so `compile_ns` includes lexing and parsing and `lex_ns` and `parse_ns` are 0; a failed run reports its whole time as `exec_ns` |
| `memory` | `object \| null` | GC and application heap measurements for the run |
| `memory.gc.liveBytes` | `number` | GC-managed bytes live at the measurement endpoint. This is the report equivalent of `Goccia.gc.bytesAllocated` |
| `memory.gc.allocatedDuringRunBytes` | `number` | Total GC-managed bytes allocated during the measured run, including allocations later collected |
| `memory.gc.peakLiveBytes` | `number` | Highest live GC-managed byte count observed during the measurement |
| `memory.gc.limitBytes` | `number` | Active GC byte ceiling from `--max-memory` or the auto-detected default |
| `memory.heap.deltaAllocatedBytes` | `number` | Change in FreePascal heap-manager allocated bytes for the measured process/thread scope |
| `memory.heap.deltaFreeBytes` | `number` | Change in FreePascal memory-manager free space. Negative values are valid and mean the process heap had less reusable free space at the end |
| `workers` | `object` | Worker logistics: used worker count, available worker count, and whether the run was parallel |
| `files` | `object[]` | Per-input results. Single-file runs use the same structure with one element |
| `files[].fileName` | `string` | Input file path or `<stdin>`; under `--hide-paths`, shown as `error.fileName` is |
| `files[].result` | any | The script completion value for that input. Serializes as `null` for both errors and JavaScript `undefined`; use `files[].ok` and `files[].error` to distinguish those cases. |

A limit spent before the entry runs, in a globals module or data file, a manifest or the host environment module, has its own `type` and `message` and names that file as `error.fileName`, in every runner; a `--global` or `--module` value, which has no file, names the entry. In `GocciaTestRunner`, `files[].error` (and its alias `results[].error`) carries the same `type`, `message`, `line`, `column`, `fileName`, and `feature` fields as `GocciaRunner` when a test file fails to compile, throws while loading, or is stopped by a limit (`--timeout`, `--max-instructions`, an uncatchable `--max-memory` refusal, or a host abort) while loading or running its suites. It also carries them when a globals module or a JavaScript module manifest does not parse, throws an error, or imports a module that does not load; they then name that module and its place. `files[].errorMessage` and `files[].failedTests` keep their flat summary text. A limit's text there is its `error.message` (`file timed out after 300ms`, `Execution exceeded instruction limit of 100000`, the memory limit's message), wherever it was spent: the file's top level, a `describe` body, a hook or a test, and a step before the entry, such as a globals module, whose `fileName` is the file that spent it, with no line or column. Failures outside those cases (other host setup failures, suites that do not finish without hitting a limit, unreadable suite reports, unhandled rejections after the suites finish, heap snapshot round-trip failures, and snapshot finalization failures) leave `error.type` empty and `line`, `column`, `fileName`, and `feature` as `null`.

### Compact JSON Output

`--output=compact-json` emits the same envelope as `--output=json` with the `build`, `memory`, `stdout`, and `stderr` fields omitted at both the top level and per-file. All console output is still available through the normalized `output` array (lines from `console.log`/`info`/`debug` and prefixed lines like `Error: ...` or `Warning: ...` from `console.error`/`warn`); script errors remain available through the structured `error` object. Use this format when you do not need build identity, memory measurements, or the raw stdout/stderr split — and want a smaller payload.

```json
{
  "ok": true,
  "output": ["hello", "Error: oops"],
  "error": null,
  "timing": {
    "lex_ns": 0,
    "parse_ns": 0,
    "compile_ns": 1700000,
    "exec_ns": 3100000,
    "total_ns": 4800000
  },
  "workers": { "used": 1, "available": 1, "parallel": false },
  "files": [
    {
      "fileName": "script.js",
      "ok": true,
      "output": ["hello", "Error: oops"],
      "error": null,
      "timing": {
        "lex_ns": 0,
        "parse_ns": 0,
        "compile_ns": 1700000,
        "exec_ns": 3100000,
        "total_ns": 4800000
      },
      "result": 42
    }
  ]
}
```

### TimeoutError in JSON

When a run exceeds the `--timeout` limit, while it compiles or while it runs, the JSON envelope reports a `TimeoutError`:

```json
{
  "ok": false,
  "build": { "version": "0.1.0-dev", "date": "2026-04-27", "commit": "abc1234", "os": "darwin", "arch": "aarch64" },
  "stdout": "",
  "stderr": "",
  "output": [],
  "error": {
    "type": "TimeoutError",
    "message": "file timed out after 100ms",
    "line": null,
    "column": null,
    "fileName": "<stdin>",
    "feature": null
  },
  "timing": { "lex_ns": 0, "parse_ns": 0, "compile_ns": 0, "exec_ns": 100300000, "total_ns": 100300000 },
  "memory": {
    "gc": {
      "liveBytes": 8192,
      "startLiveBytes": 0,
      "endLiveBytes": 8192,
      "peakLiveBytes": 16384,
      "deltaLiveBytes": 8192,
      "allocatedDuringRunBytes": 16384,
      "limitBytes": 536870912,
      "startObjectCount": 0,
      "endObjectCount": 0,
      "collections": 0,
      "collectedObjects": 0
    },
    "heap": {
      "startAllocatedBytes": 16384,
      "endAllocatedBytes": 32768,
      "deltaAllocatedBytes": 16384,
      "startFreeBytes": 8192,
      "endFreeBytes": 4096,
      "deltaFreeBytes": -4096
    }
  },
  "workers": { "used": 1, "available": 1, "parallel": false },
  "files": [
    {
      "fileName": "<stdin>",
      "ok": false,
      "stdout": "",
      "stderr": "",
      "output": [],
      "error": {
        "type": "TimeoutError",
        "message": "file timed out after 100ms",
        "line": null,
        "column": null,
        "fileName": "<stdin>",
        "feature": null
      },
      "timing": { "lex_ns": 0, "parse_ns": 0, "compile_ns": 0, "exec_ns": 100300000, "total_ns": 100300000 },
      "memory": null,
      "result": null
    }
  ]
}
```

## Related Documents

- [Errors](errors.md) -- Error types, display, and stack traces
- [Build System](build-system.md) -- `--output` and the other runner options
