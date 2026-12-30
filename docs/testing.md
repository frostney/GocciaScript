<!-- doc-length-limit: 1000 -->
# Testing

*For contributors writing, running, or debugging tests.*

## Executive Summary

- **Three testing layers** — JavaScript end-to-end tests (primary), CLI behavior tests (secondary), Pascal unit tests (tertiary)
- **Valid code → `tests/`; rejected code → `scripts/test-cli-*.ts`** — JavaScript tests assert valid code runs and returns the right result; parser/lexer **rejection** (SyntaxError, caret, error envelope) belongs in `scripts/test-cli-parser.ts` / `test-cli-lexer.ts`, because `eval` is not installed and the `Function` constructor is off by default (`--unsafe-function-constructor`), so a parse error cannot be asserted from inside a JS test
- **Built-in test framework** — `describe`/`test`/`expect` with async support, mock functions, lifecycle hooks, and Vitest-compatible matchers
- **One method per file** — Each test file focuses on a single method; edge cases are co-located with happy-path tests
- **Cover the contract, not only the example** — Include boundaries, invalid inputs and receivers, coercion/order, state transitions, and descriptors when those perspectives apply
- **Structure is checked in CI** — Run `bun run scripts/check-test-structure.ts` before submitting test-suite organization changes
- **Run with**: `lwpt build testrunner`, `bash fixtures/ffi/build.sh` once in a new checkout, and `./build/GocciaTestRunner -P tests` (see [Testing requirements](../CONTRIBUTING.md#3-testing-requirements) for `-P` and the one-time `--trust` alternative)

GocciaScript uses three testing layers in priority order:

1. **JavaScript end-to-end tests (primary)** -- `.js` tests in `tests/` that exercise the full pipeline through the same public surface that users call. Every new feature or bug fix should include tests at this layer.
2. **CLI behavior tests (CI integration)** -- Standalone scripts, mostly bun scripts under `scripts/test-cli-*.ts`, that both workflows' `cli` jobs run through `scripts/run-cli-checks.ts`, whose list is their inventory (some `test-cli-*.ts` files are modules those scripts import). They invoke `GocciaRunner`, `GocciaTestRunner`, and `GocciaBenchmarkRunner` as subprocesses and assert on exit codes, output structure, and error envelopes — above all **parser/lexer rejection** that a JS test cannot express (malformed source must fail with a `SyntaxError`, caret, suggestion, and JSON `error` envelope), plus JSON output structure, coverage CLI, source maps, numeric separator rejection, timeout handling, global injection, and config loading. The matchers these scripts share live in `scripts/test-cli/assertions.ts` and are themselves unit-tested by `scripts/test-cli-assertions.ts`, which spawns no binaries — a defect in a shared matcher silently weakens every harness that uses it, so its contract is locked by its own test.
3. **Pascal unit tests (tertiary)** -- Native `*.Test.pas` coverage for low-level front-end, data-format and host internals that are not reachable through a stable public API.

When choosing where to add coverage, prefer the most public entry point — and match the **kind** of check to the layer that can actually express it:

| What you are verifying | Where it goes | Why there |
|---|---|---|
| Valid code runs and produces the correct result — semantics, conformance, edge cases | JavaScript tests under `tests/` (run by `GocciaTestRunner`) | Exercises the full lexer → parser → compiler → VM pipeline through the public surface |
| Malformed source is **rejected** — a `SyntaxError`/early error, and its message, caret, suggestion, exit code, and JSON `error` envelope | `scripts/test-cli-parser.ts` (parser) or `scripts/test-cli-lexer.ts` (lexer), run by the CI `cli` job | A JS test **cannot** assert rejection: `eval` is not installed and the `Function` constructor is off by default, so a parse or lex error simply fails to load the whole test file. These scripts run `GocciaRunner` as a subprocess and assert on its exit code and error output |
| CLI tool contract — output formats (`--output=json`, `--format`), `--coverage`, `--source-map`, `--timeout`, global injection, config loading, `--allow-*`/`--deny-*` permissions and `--max-*` limits | the matching `scripts/test-cli-*.ts` (`test-cli.ts`, `test-cli-apps.ts`, `test-cli-config.ts`, `test-cli-permissions.ts`, `test-cli-embedded-resources.ts`), run by the CI `cli` job | Command-level behaviour over the real binaries |
| Real-network fetch behavior requiring a live listener | JavaScript requests in `scripts/fetch-e2e.sh` with `scripts/fetch_test_server.py`, on Linux also `scripts/fetch-http2-test-server.mjs`, run by the PR and non-Windows main CI `cli` jobs | The ordinary `tests/` runner has no server fixture; this still exercises the public `fetch` API through `GocciaRunner` |
| Low-level front-end, data-format or host internals not reachable from JavaScript | Pascal `*.Test.pas` | Internal-only behaviour |

A JavaScript test that merely *parses and runs* a construct — e.g. `(a / b)` evaluating to `1`, or `(/x/).test(...)` returning `true` — is a positive **execution/conformance** test. It confirms the construct works, but it does **not** prove that a *different*, malformed construct is rejected, and it is not the lexer/parser gate. When a change is about what the parser or lexer accepts or rejects (disambiguation, early errors, token classification), put the rejection cases in `scripts/test-cli-parser.ts` / `test-cli-lexer.ts`.

Do not use dynamic source execution (`Function(...)`, `eval(...)`, or equivalent runtime compilation) inside the JavaScript suite merely to smuggle parser failures into a runtime test. Keep dynamic-code assertions in `tests/` only when the dynamic-code API itself is the feature under test, such as `Function` constructor behavior. Direct `eval` is host-gated, so its private `GocciaTest262Runner` coverage belongs in `scripts/test-cli-apps.ts`, outside the JavaScript suite.

Avoid tests that lock onto private helper functions or transient implementation structure when the same behavior can be validated through a documented user-facing command or script entry point. Where native Pascal tests are still appropriate, keep them as stateless and repeatable as possible so they behave like pure input/output checks rather than process-sensitive probes.

Keep suite titles, test names, and failure messages aligned with the layer under test. End-to-end JavaScript and CLI tests should use JavaScript/runtime terminology and describe behavior at that layer, while lower-level Pascal tests may use implementation terms when that is the behavior being exercised.

## Test Organization

```text
tests/
├── built-ins/              # Built-in object tests
│   ├── Array/              # Array constructor and prototype methods
│   │   ├── constructor.js
│   │   ├── from.js         # Array.from
│   │   ├── of.js           # Array.of
│   │   └── prototype/
│   │       ├── map.js, filter.js, reduce.js, forEach.js
│   │       ├── find.js, findIndex.js, indexOf.js, lastIndexOf.js
│   │       ├── sort.js, splice.js, shift.js, unshift.js
│   │       ├── fill.js, at.js, includes.js, concat.js, reverse.js
│   │       └── ...
│   ├── ArrayBuffer/        # ArrayBuffer constructor, static/prototype methods
│   │   ├── constructor.js, isView.js, toString-tag.js
│   │   └── prototype/
│   │       └── slice.js
│   ├── Error/
│   ├── JSON/
│   ├── Map/
│   ├── Math/
│   ├── Number/             # Number methods and constants
│   │   ├── parseInt.js, parseFloat.js, isNaN.js, isFinite.js, isInteger.js
│   │   ├── isSafeInteger.js, epsilon.js, maxSafeInteger.js
│   │   └── maxValue.js, minValue.js, nan.js
│   ├── Object/             # Object static and prototype methods
│   │   ├── keys.js, values.js, entries.js, assign.js, create.js, is.js
│   │   ├── defineProperty.js, defineProperties.js, getOwnPropertyDescriptor.js
│   │   ├── freeze.js, isFrozen.js
│   │   ├── getPrototypeOf.js, setPrototypeOf.js
│   │   ├── fromEntries.js, groupBy.js
│   │   ├── prototype/      # Object.prototype instance methods
│   │   │   ├── toString.js, hasOwnProperty.js, isPrototypeOf.js
│   │   │   ├── propertyIsEnumerable.js, toLocaleString.js, valueOf.js
│   │   └── ...
│   ├── Promise/             # Promise constructor, static methods, microtask ordering
│   │   ├── constructor.js, resolve.js, reject.js
│   │   ├── all.js, all-settled.js, race.js, any.js
│   │   ├── microtask-ordering.js, thenable-adoption.js
│   │   └── prototype/
│   │       ├── then.js, catch.js, finally.js
│   ├── Set/
│   ├── SharedArrayBuffer/  # SharedArrayBuffer constructor, prototype methods
│   │   ├── constructor.js, toString-tag.js
│   │   └── prototype/
│   │       └── slice.js
│   ├── String/
│   │   └── prototype/
│   ├── structuredClone/    # structuredClone tests (primitives, objects, collections, errors, arraybuffer)
│   ├── Symbol/
│   └── TypedArray/         # TypedArray constructors, prototype methods
│       ├── constructors.js, element-access.js, buffer-sharing.js
│       ├── from.js, of.js  # Static methods at top level
│       └── prototype/      # Instance methods (one file per method, edge cases included)
│           ├── fill.js, map.js, filter.js, reduce.js, reduceRight.js
│           ├── indexOf.js, lastIndexOf.js, includes.js
│           ├── find.js, findIndex.js, findLast.js, findLastIndex.js
│           ├── sort.js, reverse.js, slice.js, subarray.js
│           ├── set.js, copyWithin.js, at.js, with.js
│           ├── every.js, some.js, forEach.js, join.js
│           ├── toReversed.js, toSorted.js
│           └── values.js, keys.js, entries.js
│
└── language/               # Core language feature tests
    ├── classes/            # Class declarations, inheritance, private fields/methods/getters/setters
    ├── declarations/       # let, const
    ├── decorators/         # TC39 Stage 2.7 decorators and decorator metadata
    ├── expressions/        # Arithmetic, comparison, logical, destructuring, trailing commas, etc.
    │   ├── addition/       # Addition with ToPrimitive
    │   ├── arithmetic/     # Division (IEEE-754 signed zeros, Infinity), exponentiation (Infinity edge cases)
    │   ├── bitwise/        # Bitwise OR, AND, XOR, NOT, shifts
    │   ├── modulo/         # Floating-point modulo
    │   ├── conditional/    # Ternary precedence
    │   ├── optional-chaining/  # Optional chaining (?.) edge cases
    │   ├── trailing-commas.js  # Trailing commas in calls, parameters, constructors
    │   └── ...
    ├── functions/          # Arrow functions, closures, higher-order, recursion
    │   └── function-length-name.js  # Function.length and Function.name
    ├── identifiers/        # Unicode support, reserved words
    ├── modules/            # Import/export
    ├── objects/            # Object literals, methods, computed properties
    ├── statements/         # if/else, switch/case/break, try/catch/finally
    │   ├── try-catch/      # Try-catch-finally edge cases
    │   └── unsupported-features/    # Warning-mode recovery tests for disabled compatibility syntax
    └── unary-operators.js
```

Constructor requirements belong with the constructor they constrain. For
example, the `Map()`-without-`new` rejection belongs in
`tests/built-ins/Map/constructor.js`, not in a shared
`tests/built-ins/constructors/require-new.js` file.

### File Naming and Layout Conventions

Follow these rules when creating or organizing test files:

**1. One method per file** — Each built-in method or static function gets its own test file. Never bundle multiple methods into a single file like `prototype-methods.js` or `static-methods.js`.

```text
# Correct — each method is its own file
tests/built-ins/TypedArray/prototype/fill.js
tests/built-ins/TypedArray/prototype/map.js
tests/built-ins/TypedArray/prototype/indexOf.js

# Wrong — multiple methods in one file
tests/built-ins/TypedArray/prototype-methods.js
```

**2. Prototype methods go in a `prototype/` subfolder** — Instance methods (e.g., `Array.prototype.map`) live in `BuiltIn/prototype/methodName.js`. Static methods and constructor tests live directly in the `BuiltIn/` folder (no separate `static/` subfolder).

```text
tests/built-ins/TypedArray/
├── constructors.js              # new TypedArray(...) constructor variants
├── buffer-sharing.js            # Buffer sharing behavior across views
├── from.js, of.js               # Static methods at top level
└── prototype/                   # Instance methods
    ├── at.js
    ├── fill.js
    ├── indexOf.js
    ├── map.js
    └── ...
```

**3. Edge cases are co-located, not separate** — Edge cases (NaN handling, Infinity, negative indices, empty arrays, clamping, etc.) belong **in the same file** as the happy-path tests for that method. Do **not** create standalone `edge-cases.js` files — they become disconnected from the feature they test and make it unclear which method the edge case validates.

```javascript
// tests/built-ins/TypedArray/prototype/fill.js — CORRECT
describe("TypedArray.prototype.fill", () => {
  test("fills entire array", () => { ... });
  test("fills with start and end", () => { ... });

  // Edge cases are part of the same file
  test("negative start index counts from end", () => { ... });
  test("NaN fill value becomes 0 for integer types", () => { ... });
  test("Infinity clamps to 255 for Uint8ClampedArray", () => { ... });
});
```

```text
# Wrong — edge cases in a separate catch-all file
tests/built-ins/TypedArray/edge-cases.js
```

**4. Object prototype methods use `prototype/` too** — `Object.prototype.toString`, `Object.prototype.hasOwnProperty`, etc. follow the same convention as Array. Use `Object/prototype/toString.js`, not `Object/prototype-toString.js`.

```text
tests/built-ins/Object/
├── keys.js                      # Object.keys (static method)
├── assign.js                    # Object.assign (static method)
├── prototype/                   # Instance methods on Object.prototype
│   ├── toString.js
│   ├── hasOwnProperty.js
│   ├── isPrototypeOf.js
│   ├── propertyIsEnumerable.js
│   ├── toLocaleString.js
│   └── valueOf.js
```

**5. Test titles should match the test layer** — `describe(...)` and `test(...)` strings should use the vocabulary of the layer they exercise. End-to-end JavaScript tests should avoid leaking Pascal implementation terms; lower-level Pascal tests do not need that restriction.

```javascript
// Correct — end-to-end JavaScript test uses JavaScript/runtime terminology
test("JSON.stringify preserves round-trip precision for large fractional floating-point numbers", () => {
  // ...
});

// Wrong — end-to-end JavaScript test leaks Pascal implementation terms
test("JSON.stringify preserves round-trip precision for large fractional doubles", () => {
  // ...
});
```

**6. Cross-surface files are narrow exceptions** — A file may span several
methods only when the behavior itself is one indivisible cross-surface
contract, not merely because the methods are related or share an
implementation. Examples include a proposal-version absence contract such as
`Temporal/removed-methods.js`, or a constructor-family invariant such as
`Error/error-prototype-constructor.js`. A shared receiver-branding matrix such
as `Date/prototype/receiver-branding.js` is also appropriate when it verifies
the same internal-slot requirement across methods without duplicating that
matrix in every method file.

These exceptions must be:

- named after the single contract rather than `methods.js`, `misc.js`, or
  `error-cases.js`;
- explicitly allowlisted in `scripts/check-test-structure.ts` with a concrete
  reason;
- kept small enough that a failure still identifies the contract that broke.

`tests/built-ins/prelude-intrinsics` is one such contract by directory: a file per prelude (or per group of small
ones) checks that its built-ins look up nothing a script can replace, across every method and getter it defines,
with `helpers/tripwire.js`. `scripts/check-test-structure.ts` requires a file for each prelude rather than an
allowlist entry for each file ([Captured intrinsics](adding-built-in-types.md#captured-intrinsics)).

Shared setup or table data is not by itself a reason to combine operations.
Prefer a helper imported by focused files when several operations need the same
fixtures.

### Helpers and fixtures

A module or data file that tests import or read, and that declares no tests of
its own, goes in a `helpers/` directory beside them (or in the repository's
`fixtures/` directory when several folders share it). `GocciaTestRunner -P
tests` does not collect files under a directory named `helpers` or `fixtures`
(or `node_modules`), so a helper may throw, fail to parse or reach outside its
folder on load: only the tests that import it evaluate it. Every other script
file under `tests/` is a test file and runs on its own.

`scripts/check-test-structure.ts` enforces the rule both ways: a script under
`tests/` outside those directories that registers no `describe`, `test` or `it`
fails the check, and so does a script inside `helpers/` or `fixtures/` that
registers one, since the runner would never run it. The CI drivers that walk
`tests/` themselves (`scripts/run-wasm-test-suite.js`,
`scripts/engine/gcstress-tests.py` and
`scripts/engine/artifact-roundtrip-tests.py`) skip the same directories.

### Coverage Perspectives

A passing happy-path example proves only that one route works. For every method
or operation, inspect its public contract and implementation branches, then add
the perspectives that can change its observable result:

- ordinary behavior, including more than one representative input where the
  operation has distinct modes;
- boundaries and sentinels such as empty input, zero and signed zero, `NaN`,
  infinities, minimum/maximum values, and first/last valid indexes;
- invalid arguments and incompatible receivers, including the exact error type;
- argument coercion, throwing coercions, and observable evaluation order;
- repeated calls and state transitions for mutable or stateful APIs;
- property metadata and descriptors for exposed built-in properties;
- independent expected values for encoders/decoders and getters/setters rather
  than round trips that can let two matching defects cancel out.

Not every bullet applies to every operation. Each added test must protect an
observable contract or a meaningful implementation branch; do not add
combinatorial duplicates merely to satisfy a checklist.

### Structural Check

Run the test-suite structure check after adding or reorganizing JavaScript
tests:

```bash
bun run scripts/check-test-structure.ts
```

The check rejects catch-all filenames, known multi-operation files, reliably
detectable prototype-method suites outside `prototype/`, parser-rejection
assertions hidden behind `Function(...)` or `eval(...)`, and a test file or helper
on the wrong side of a `helpers/` or `fixtures/` directory
([Helpers and fixtures](#helpers-and-fixtures)). Dynamic-code rejection
tests are allowed only where the dynamic-code API itself is under test.

### Cross-Platform Newline Rules for Data Format Parsers

When a parser implements a format with spec-defined newline semantics, test the format semantics directly instead of inheriting the host OS newline convention.

- Do not treat `LineEnding` / `sLineBreak` as the expected runtime result for parsed data just because the test is running on Windows.
- Prefer explicit `\r\n` or `#13#10` fixtures when adding regression tests for multiline parsing, folding, or block-scalar behavior.
- Assert the format-defined canonical result. Example: TOML multiline strings normalize recognized newlines to LF (`\n`) even when the source text uses CRLF.
- For parser inputs that come from files, use `Goccia.TextFiles.ReadUTF8FileText` for file I/O and `Goccia.TextSemantics` helpers (`CreateFileTextLines`, `StringListToLFText`, newline normalization) for parser-facing text. Avoid `TStringList.LoadFromFile` and `string(UTF8String(...))`. Keep file text as `UTF8String` until parser entry, canonicalize parser-facing source text to LF through the shared text semantics, and add at least one regression that hits the real file-loading path with non-ASCII data.
- When code needs a "10 characters" or "first identifier code point" style rule on UTF-8 text, do not use raw `Length`, `Copy`, or byte indexing on `string`/`UTF8String`; those operate on bytes under our FPC settings.
- Keep one public-surface regression in `tests/` and, when the parser exposes a reusable native utility like `TGocciaTOMLParser`, add a focused Pascal regression alongside it as well.

### Test Metadata (Optional)

Test files can include JSDoc-style metadata inspired by test262:

```javascript
/*---
description: Tests for basic addition operations
features: [addition, arithmetic]
---*/
```

## Running Tests

### Build the GocciaTestRunner

```bash
lwpt build testrunner
bash fixtures/ffi/build.sh
```

The second command builds the native library that the FFI tests load, from
`fixtures/ffi/fixture.c`. It needs a C compiler, and only a new checkout or a
change to that file needs it.

### Run All Tests

```bash
./build/GocciaTestRunner -P tests
```

The whole suite must pass. Test subtrees that require opt-in parser or runtime behavior declare it with a local `goccia.json` (for example, `tests/language/asi/goccia.json` enables ASI). Subtrees that reach outside their own directory declare the grant in a `permissions` block, with scopes relative to that config file: `tests/built-ins/FFI` (`allow-ffi` for the repo's `fixtures/ffi`), `tests/built-ins/fetch` (`allow-net` for the loopback test server and `example.com`), `tests/built-ins/fetch-idna` (`allow-net` and `deny-net` scopes in Unicode and in ASCII, for `.invalid` names), `tests/built-ins/Array/gc`, `tests/built-ins/Goccia/expect/watched-values`, `tests/built-ins/JSON/gc`, `tests/built-ins/ShadowRealm`, `tests/built-ins/TypedArray/prototype`, `tests/language/modules/**`, `tests/language/source-type`, and `tests/language/source-type-detection/**` (`allow-read` for shared fixtures and helpers), and `tests/language/modules/node-modules` (also `allow-import` for its committed `node_modules`). Declaring the grant beside the tests that need it, rather than passing `--allow-*` to the whole run, keeps every other folder under the default profile; see [Permissions](permissions.md#config-files).

Those permission blocks, and the `unsafe-*` keys some folders set, only take effect once the configs are accepted; without that, the runner refuses the whole run and lists each untrusted config. [Testing requirements](../CONTRIBUTING.md#3-testing-requirements) covers `-P` and `--trust`.

### Run a Specific Test File

```bash
./build/GocciaTestRunner tests/language/expressions/addition/basic-addition.js
```

### Run a Test Category

```bash
./build/GocciaTestRunner tests/built-ins/Math/
```

### GocciaTestRunner Options

| Flag | Description |
|------|-------------|
| `--no-progress` | Suppress per-file progress output |
| `--no-results` | Suppress test results summary |
| `--exit-on-first-failure` | Stop on the first test failure **or suite error** (a throwing `describe`, a failed `beforeAll`/`afterAll`). Under `--jobs` the worker queue is cancelled too; files that never ran are omitted from the report rather than counted as failures. It stops the queue, not the run — see [Stopping behaviour](#--exit-on-first-failure-stopping-behaviour) |
| `--silent` | Suppress all console output from test scripts |
| `--heap-snapshots` | Check [heap snapshot round trips](heap-snapshots.md#round-tripping-the-javascript-suite) for objects observed by `expect()` |
| `--jobs=N` / `-j N` | Number of parallel worker threads (default: CPU count) |
| `--update-snapshots` / `-u` | Create, update, and prune snapshots |
| `--update` | Vitest-compatible alias for `--update-snapshots` |
| `--test-timeout=N` | Per-test timeout in ms (0 disables); the test is marked `TIMEOUT` and the run continues |
| `--describe-timeout=N` | Per-`describe` timeout in ms (0 disables). It times only the `describe` callback, the wait for an `async` one included, not the tests it registers; when it fires, the suite is aborted: its tests do not run, a suite error fails the file, and the rest of the file runs ([Test File Structure](testing-api.md#test-file-structure)) |
| `--output=json\|compact-json\|<file>` | JSON envelope to stdout (`compact-json` omits `build`, `memory`, `stdout`, `stderr`), or the full envelope to a file |
| `--no-vitest-compat` | Leave the bare `vitest` specifier unresolved; see [the `vitest` shim](testing-api.md#the-vitest-compatibility-shim) |

Run `./build/GocciaTestRunner --help` for the full list, including engine, permission, limit, coverage, and config-trust options.

#### `--exit-on-first-failure` stopping behaviour

The flag stops the **file queue**, not the run in progress:

- **Sequential (`--jobs=1`)** — execution stops at the failing file; no file
  after it runs.
- **Parallel (`--jobs=N`, `N > 1`)** — the queue is cancelled, but files a
  worker already picked up run to completion, and a worker reaching for its
  next file before the cancellation is visible starts that one too. Files after
  the failure can therefore still execute: expect roughly the failing file's
  position plus about one file per worker. The exact count depends on
  scheduling and is **not** reproducible between runs — do not assert on it.

Files the queue never reached are omitted from the report rather than counted
as failures, so reported totals shrink as workers are added. For a
deterministic "everything up to the failure and nothing after" run — bisecting,
or a reproducible failure list — use `--jobs=1`.

```bash
# CI-friendly: no progress, stop on first failure
./build/GocciaTestRunner tests --no-progress --exit-on-first-failure

# Deterministic stop: nothing after the failing file runs
./build/GocciaTestRunner tests --no-progress --exit-on-first-failure --jobs=1

# Silent mode: only show results, suppress script console output
./build/GocciaTestRunner tests --silent

# Run tests with 4 parallel workers; --jobs=1 forces sequential execution
./build/GocciaTestRunner tests --jobs=4
```

#### A file that fails or hangs fails on its own; an engine fault stops the run

A file whose host setup fails, such as a module that cannot be read, is
recorded as one failed test with the error's message, and the run goes on with
the other files. Each file runs under its own `--timeout` (30 seconds by
default; `--timeout=0` disables it), counted from the moment the file is handed
to the engine. The `vi.mock` hoisting, the parser and the compiler look at it as they go, the VM checks
it at every backward jump and call, and built-in loops poll it, so a file too
large to compile in time or stuck in a loop ends at its deadline as a failed
file (`file timed out after Nms`) instead of holding up the run, and the next
file runs as before on the same worker, in an engine of its own. Compiled code keeps the
deadline too, but the optimizing tier stays out of a run with an instruction
budget or a frame bound. To test the baseline JIT and the optimizing tier
(Linux x86-64), lower the threshold with `GOCCIA_JIT_HOT=1`: every worker
compiles its own files. An engine fault (an access
violation, a failed internal assertion, an invalid pointer) is no verdict on the
file: the run stops there with exit code `70` and the `Engine fault:`
diagnostic, prints no summary or report, and starts no further file ([CLI
conventions](contributing/cli-conventions.md#exit-codes)).

### Snapshot Testing

`toMatchSnapshot()` writes external snapshots to `__snapshots__/<test-file>.snap` beside the test file; `toMatchInlineSnapshot()` inserts or updates them in the test source. A test file given by a bare name (`GocciaTestRunner a.test.js`) is in the working directory, so both are written relative to it; an inline snapshot of a symbolic link is written into the file the link points to. Both use Vitest-compatible formatting and escape lone UTF-16 surrogates as `\uXXXX` template escapes (in `.snap` keys and values, and in inline template literals, keeping valid pairs as UTF-8), while `.snap` reads decode `\uXXXX` and `\u{...}` so lone surrogates survive under any locale; older `.snap` files that dropped a lone surrogate fail until updated with `-u`. The runner refuses a `.snap` file
or a `__snapshots__` directory that is a symbolic link rather than read, write,
or delete through it, so a link committed to a repository cannot redirect a
snapshot update outside the project; a snapshot file is replaced by writing
beside it and renaming.

```javascript
test("user", () => {
  const user = { id: 42, name: "Ada" };

  expect(user).toMatchSnapshot("public user");
  expect(user).toMatchInlineSnapshot({
    id: expect.any(Number),
  });
});
```

The first object argument is a snapshot property shape. Matching happens before any write: a shape that does not match fails with `Snapshot properties mismatched` before the value is formatted, so no snapshot serializer runs, nothing is written and the snapshot still counts as checked, as in Vitest. A received value that is not an object under a shape, a shape comparison that throws and a serializer that throws end the matcher the same way: the snapshot counts and is checked, so a later snapshot in the test keeps its number and the stored entry is neither obsolete under CI nor removed by `-u`. Of these, only an inline snapshot whose serializer throws leaves an external entry of the same name unchecked, as an inline snapshot that is compared does in Vitest's `SnapshotState.match`. The stored value replaces
shaped fields with their asymmetric matcher descriptions. It is matched as `.toMatchObject()` matches ([Test Framework API](testing-api.md)), and under a key a value that is not an object, which a shape without keys matches, is stored as it is, as is an array an object shape describes there or at the top. Snapshot shapes support `expect.anything`, `expect.any`,
`expect.closeTo`, `expect.arrayContaining`, `expect.objectContaining`,
`expect.stringContaining`, `expect.stringMatching`, and
`expect.schemaMatching`, plus `expect.toBeOneOf`, `expect.toSatisfy`,
`expect.toBeFasterThan`, `expect.toBeSlowerThan`, and the asymmetric form of each `expect.extend` matcher ([Custom Matchers](testing-custom-matchers.md)), including their supported
`expect.not` forms. Snapshot
assertions themselves do not support `.not`.

A snapshot names an object by its constructor's `name`, so an instance of `class Bytes extends Uint8Array` prints as
`Bytes [ … ]`. An `arguments` object, a `Map` and a `Set` print as `Arguments`, `Map` and `Set`; a `Map` or `Set` with a
`Symbol.toStringTag` of its own prints as an object, without its entries, under its class's name.

Local runs create missing snapshots. Existing mismatches fail until the runner is invoked with `-u`, `--update`, or
`--update-snapshots`; update mode also prunes obsolete entries. Unless an explicit update flag is supplied, environments
detected as CI by Vitest's `std-env` provider conventions—including GitHub Actions, GitLab, TeamCity, Buildkite,
CircleCI, `CI`, and `CONTINUOUS_INTEGRATION`—do not write snapshots and fail on missing, mismatched, or obsolete
entries. External snapshots are unavailable for stdin input. Existing inline snapshots can be compared from stdin, but
they cannot be created or updated there. An external snapshot is stored under its test's title, with the suites' names before it and a counter after, so a title that changes leaves the old entry obsolete and its test without one. That includes a `test.each` title, which prints its arguments as Vitest's title does ([Parameterized Tests](testing-api.md#focus-placeholders-and-parameterized-tests)): `test.each([[new Error("boom")]])("row %s", …)` stores its snapshot as `row Error: boom 1`. After a title changes, `--update-snapshots` writes the new entry and removes the old one.

Register a Vitest/pretty-format-compatible serializer when a test value needs a
domain-specific representation. The most recently registered serializer runs
first and must provide `test` plus either `serialize` or legacy `print`:

```javascript
expect.addSnapshotSerializer({
  test(value) {
    return value?.kind === "point";
  },
  serialize(value) {
    return `Point(${value.x}, ${value.y})`;
  },
});
```

Native embedders can replace snapshot persistence and source editing through
`IGocciaSnapshotHost`. See
[ADR 0096](adr/0096-host-injected-snapshot-testing.md) for the boundary.

**Official YAML Suite**

For YAML 1.2.2 checks against a prepared checkout of the official `yaml-test-suite` data branch, run:

```bash
lwpt build yamlcompliancerunner
./build/GocciaYAMLComplianceRunner --suite-dir=/path/to/yaml-test-suite --output=tmp/yaml-suite-results.json
```

Like the TOML runner below, it verifies the checkout against `tests/compliance/yaml-test-suite.pin` without fetching or cloning, and runs each case in its own worker process. A case is a directory with an `in.yaml`, at the top level or as a numbered variant one level down; the `name/` and `tags/` directories are symlink indexes of the same cases and are skipped. A valid case passes when `TGocciaYAMLEventParser` gives the events of its `test.event` and, where the case has `in.json`, when `TGocciaYAMLParser.ParseDocuments(...)` gives those JSON values: a tagged node compares as its content and an object's keys as a set. The suite has no `in.json` for some valid cases, most of them with mapping keys JSON cannot hold (Goccia turns those into canonical strings), so their events are what they are checked by. Two of them, `2JQS` and `X38W`, repeat a mapping key, so their documents fail to load (YAML 1.2.2 3.3); the runner counts that load failure as passing only for a valid case without `in.json` whose events match. A case with an `error` file passes when the event parser rejects it.

The runner exits non-zero when any case fails. `scripts/test-yaml-compliance-runner.py` checks each outcome on small prepared suites. `.github/scripts/run-yaml-compliance.sh` checks out the pinned suite and runs the runner, in `pr.yml`'s `build` job and in `ci.yml`'s `test` job.

**Official TOML Suite**

For TOML 1.1.0 checks against a prepared checkout of the official `toml-test` corpus, run:

```bash
lwpt build tomlcompliancerunner
./build/GocciaTOMLComplianceRunner --suite-dir=/path/to/toml-test --output=tmp/toml-suite-results.json
```

The runner verifies the checkout against `tests/compliance/toml-test.pin` without fetching or cloning. It launches its private worker mode once per case, applies a bounded `--jobs` limit (defaulting to the online processor count through the same detector as TestRunner), and classifies mismatches, false accepts, false rejects, timeouts, crashes, and infrastructure failures. Valid cases are compared with the official tagged JSON fixtures through `TGocciaTOMLParser.ParseDocument(...)`, preserving scalar distinctions such as `integer`, `float`, `datetime`, `datetime-local`, `date-local`, and `time-local`.

The runner prints a human summary, optionally writes the shared compliance JSON envelope with `--output`, and exits non-zero for compliance or infrastructure failures.

The harness and any file-backed parser regression must read source text as
UTF-8 bytes first and decode it strictly before handing UTF-16 text to the
parser. Do not place encoded bytes in a Pascal string or rely on compiler code
pages. The shared `Goccia.TextEncoding` and `Goccia.FileUtils` boundaries keep behavior
identical on Windows and non-Windows hosts and prevent mojibake such as
`José -> JosÃ©`.

**Official JSON5 Suite**

The upstream JSON5 parser cases are committed as an ordinary generated JavaScript test suite. Run parser and stringify compliance directly through TestRunner:

```bash
lwpt build testrunner
./build/GocciaTestRunner tests/built-ins/JSON5/upstream-parse.js tests/built-ins/JSON5/stringify.js --output=tmp/json5-suite-results.json
```

The generated suite records the revision in `tests/compliance/json5.pin`. TestRunner owns concurrency, per-file timeouts, aggregation, exit status, and the JSON report. Invalid JSON5 remains input to `JSON5.parse(...)` inside valid outer JavaScript. Normal compliance execution requires neither an upstream checkout, Python, nor Node.js.

Maintainers regenerate the JavaScript suite from an already-prepared checkout:

```bash
node scripts/regenerate-json5-tests.js /path/to/json5 <pinned-sha> tests/built-ins/JSON5/upstream-parse.js
```

Regeneration uses Node.js 22.15+ on the 22.x line or 23.5+ (both provide synchronous ESM module hooks via `module.registerHooks`) to execute the upstream ES module reference tests, verifies and records the checkout commit, and is intentionally separate from normal compliance runs. It reads upstream's ES module layout (`test/parse.test.js` and `test/errors.test.js`) and refuses a checkout from before upstream adopted it on 15 Oct 2026.

**web-platform-tests URL cases**

Three suites in `tests/built-ins/URL/` are generated from web-platform-tests' `url/resources/` data at the revision in `tests/compliance/wpt-url.pin`, and run with the rest of the JavaScript suite. Each checks the cases of its data files as WPT's own drivers do. A test is one case under one driver check and is named by the case's input (for a setter case, its URL, attribute and new value), so a case that a second check also covers, such as a parsing case with an origin, has a test for each. Each file's header says how many cases it holds:

| Suite | WPT data | Checked as |
|---|---|---|
| `wpt-urltestdata.js` | `urltestdata.json`, `urltestdata-javascript-only.json` | `url-constructor.any.js`: `new URL(input, base)` throws a `TypeError` for a failure case, and otherwise has the expected `href`, `protocol`, `username`, `password`, `host`, `hostname`, `port`, `pathname`, `search`, `searchParams` (where the case lists it) and `hash`. `url-origin.any.js`: each case that lists an `origin` has it. |
| `wpt-setters.js` | `setters_tests.json` | `url-setters.any.js`: setting the attribute on `new URL(href)` leaves each expected attribute with its value. |
| `wpt-idna.js` | `toascii.json`, `IdnaTestV2.json`, `IdnaTestV2-removed.json` | `toascii.window.js`, `IdnaTestV2.any.js`, `IdnaTestV2-removed.any.js`: `new URL("https://" + input + "/x")` has the expected host or throws a `TypeError`, and for `toascii.json` the `host` and `hostname` setters too. A case that expects success through a code point the IDNA data's Unicode version does not assign is left out, and the file says how many. |

WPT's `<a>` and `<area>` variants of these drivers need a DOM and are not run. To move to a new WPT revision, change the pin and regenerate all three suites with network access:

```bash
node scripts/regenerate-wpt-url-tests.js "$(cat tests/compliance/wpt-url.pin)" tests/built-ins/URL
```

**web-platform-tests for the web APIs**

`tests/web-platform-tests/` runs WPT's testharness.js tests for the other web APIs at the revision in `tests/compliance/wpt-web-apis.pin`, with the rest of the JavaScript suite. Each suite holds one WPT `.any.js` file and the support scripts its `META` lines name, and runs them under WPT's own `testharness.js` (`helpers/testharness.js`); each WPT subtest is one runner test, named as WPT names it, plus a `harness status` test per file ([ADR 0249](adr/0249-web-platform-tests-run-through-wpt-testharness-one-runner-test-per-subtest.md)). A subtest that does not pass is listed in `helpers/expectations.js`: a known failure names its issue, and its test fails once the subtest passes, so the entry goes with the fix; a left-out subtest is skipped with its reason.

| WPT directory | Run | Left out |
|---|---|---|
| `encoding` | 22 `.any.js` files; `single-byte-decoder.any.js` as its `?TextDecoder` variant | `idlharness.any.js` (fetches IDL from wptserve); `replacement-encodings.any.js`, `unsupported-encodings.any.js` and the `?XMLHttpRequest` variant (XMLHttpRequest) |
| `dom/events` | all 9 `.any.js` files | None |
| `dom/abort` | all 4 `.any.js` files | None |
| `html/webappapis/atob` | `base64.any.js` | None |
| `html/webappapis/microtask-queuing` | both `.any.js` files | None |
| `html/webappapis/timers` | 5 `.any.js` files | `evil-spec-example.any.js` (a string handler, which needs `eval`); `negative-setinterval`, `negative-settimeout`, `type-long-setinterval` and `type-long-settimeout` (a `single_test` that the worker wrapper's `done()` completes before its timers run, so it passes whatever they do) |
| `html/webappapis/structured-clone` | `structured-clone.any.js` | None |
| `FileAPI` | `unicode.any.js` | `fileReader.any.js` (FileReader); `idlharness.any.js` (fetches IDL from wptserve) |
| `FileAPI/blob` | 9 `.any.js` files | `Blob-stream.any.js` and `Blob-textStream.any.js` (ReadableStream, #1562) |
| `FileAPI/file` | `File-constructor.any.js`, `File-constructor-endings.any.js` | the 4 `send-file-formdata*.any.js` files (FormData, and wptserve's echo endpoint) |
| `fetch/api/headers` | 9 `.any.js` files | `header-values`, `header-values-normalize` and `header-values-last-event-id.any.js` (requests to wptserve, by `fetch()` or `XMLHttpRequest`); `headers-forbidden-override` and `headers-no-cors.any.js` (`Request`) |
| `fetch/api/response` | 9 `.any.js` files | `response-blob-realm.any.js` (a window only); `response-headers-guard.any.js` (wptserve); `response-consume-empty`, `response-consume-stream` and `response-init-002.any.js` (`FormData`); `response-cancel-stream`, `response-error-from-stream`, `response-from-stream`, `response-stream-bad-chunk`, and the seven `response-stream-disturbed-*` files (a body as a `ReadableStream`) |
| `fetch/api/basic` | `historical`, `scheme-about`, `scheme-data`, `stream-safe-creation` and `text-utf8.any.js` | the other 28 `.any.js` files: they fetch from wptserve, by a relative URL, through the test's own location or with `{{host}}` placeholders wptserve fills in, upload a `ReadableStream`, or run only in a window |
| `fetch/api/body` | None | `formdata`, `mime-type` and `textstream.any.js` (`FormData`, `Request`, and `textStream()`'s `ReadableStream`) |
| `fetch/api/request` | `request-consume.any.js`, whose `Response` subtests run | the other 21 `.any.js` files: they construct a `Request`, and fetch from wptserve too where they fetch; the seven `request-cache-*` files only fetch from wptserve, and `request-bad-port.any.js` needs its proxy auto-config file |

GocciaScript ships no `Request`, `FormData`, `ReadableStream` or `XMLHttpRequest`, and a test here has no wptserve to fetch from, so a fetch subtest that needs one of them is left out, in `helpers/expectations.js` when its file runs. A file whose variants only split its subtests into ranges runs once, whole. `helpers/common-sab.js` stands in for WPT's `common/sab.js`, which makes `SharedArrayBuffer`s through `WebAssembly.Memory`. To move to a new WPT revision, change the pin and regenerate with network access; the generator lists directories through GitHub's API, so pass a token, and it fails when a directory holds an `.any.js` file it neither runs nor leaves out. It removes a suite it wrote for a file it no longer runs. `harness/` holds the adapter's own regression tests, which are not generated:

```bash
GITHUB_TOKEN="$(gh auth token)" node scripts/regenerate-wpt-web-api-tests.js "$(cat tests/compliance/wpt-web-apis.pin)" tests/web-platform-tests
```

### Pinned es-toolkit library probes

The bounded es-toolkit lane runs named public-package probes and emits classified JSON without making a whole-suite percentage claim.
See [es-toolkit Validation](es-toolkit-validation.md) for the pinned artifact,
command, failure taxonomy, and sandbox/host-surface boundaries.

### Run Pascal Unit Tests

```bash
lwpt test
```

It compiles and runs every `*.Test.pas` program, each with an empty temp folder of its own, and fails when one leaves anything there ([Temp Directories in Pascal Tests](#temp-directories-in-pascal-tests)).

## Writing Tests

See [Test Framework API](testing-api.md) for the complete test authoring reference including assertions, mocks, lifecycle hooks, async patterns, and cross-runtime compatibility. To add matchers of your own, see [Custom Matchers](testing-custom-matchers.md).

## Test Principles

1. **JavaScript tests are the source of truth** — The JavaScript test suite is the primary mechanism for verifying correctness and ECMAScript compatibility. If a behavior isn't covered by a JavaScript test, it isn't guaranteed.

2. **Isolation** — Each test file is independent. No shared state between files. The GocciaTestRunner runs each file on a thread of its own in a fresh `TGocciaEngine` (`Goccia.Embed`); an engine's heap, realms and intrinsics belong to its thread and are freed with the engine when the file ends, so userland mutations in one file — including non-configurable property additions to `Array.prototype` or `Object.prototype` — cannot leak into the next file. When multiple explicit input paths are passed, the runner also keeps folder configs per-file; use `--config` for a deliberately shared root config. Native state that is process-wide is the exception: parallel workers are threads of one process, so they share the 64 FFI callback slots. FFI tests close every persistent callback in a `finally` block, and a check that needs the whole slot table runs in a process of its own (`scripts/test-cli-ffi-callback-slots.ts`). The engine also remembers, for the rest of the process, that a second realm was created (a ShadowRealm or `$262.createRealm()`), and takes other code paths from then on; a check for a path that only a process without a second realm reaches runs each program in a process of its own (the section "throws after super() in a lone process do not fault" of `scripts/test-cli-apps.ts`).

3. **Grouped by feature** — Tests are organized by the feature they validate, mirroring the structure of the language specification. Prototype methods live in `prototype/` subfolders; static methods live in the built-in's root folder.

4. **One method per file** — Each test file focuses on a single method, operation, or language feature. `fill.js` tests `TypedArray.prototype.fill`; `map.js` tests `Array.prototype.map`. Never bundle multiple methods into a single file.

5. **Edge cases are co-located** — Edge cases are co-located with happy-path tests (see [File Naming and Layout Conventions](#file-naming-and-layout-conventions)).

6. **One scenario per test** — Keep each `test(...)` focused on a single behavior branch or input class. If `undefined`, `null`, and missing input go through different validation paths, they should be three tests, not one combined test. Combining many assertions into one block makes failures harder to localize and silently reduces test-count granularity during refactors.

7. **Readable as specification** — Test names should describe the expected behavior. A passing test suite serves as living documentation of what GocciaScript supports.

8. **Always pass an error constructor to `.toThrow()`** — When testing that code throws, pass the expected error constructor (`TypeError`, `RangeError`, `SyntaxError`, `Error`, etc.) to `.toThrow()` rather than calling it bare. This ensures the test verifies the correct error type, not just that *something* throws. For async code, prefer `await expect(promise).rejects.toThrow(TypeError)` over manually checking `err.name`.

```javascript
// Preferred — verifies the error type
expect(() => null.foo).toThrow(TypeError);
expect(() => new Array(-1)).toThrow(RangeError);
await expect(Promise.reject(new TypeError("boom"))).rejects.toThrow(TypeError);

// Acceptable for cases where the error type is implementation-defined
expect(() => riskyOp()).toThrow();

// Avoid — doesn't verify the error type
expect(() => null.foo).toThrow();  // passes even if the wrong error is thrown

// Avoid — bypasses the matcher and only inspects a stringly-typed property
promise.catch((err) => {
  expect(err.name).toBe("TypeError");
});
```

## Testing Strategy Design Decision

JavaScript end-to-end tests are the **primary** testing mechanism. Every new feature or bug fix must include tests that validate the behavior through the full pipeline (lexer → parser → compiler → VM execution) using the most public surface available.

- **Specification by example** -- Each test file is a runnable specification of expected behavior.
- **End-to-end validation** -- Tests exercise the full pipeline, catching integration issues that unit tests would miss.
- **Readable specifications** -- JavaScript test files are readable by anyone familiar with Jest/Vitest conventions.
- **Source of truth** -- If a behavior isn't covered by a JavaScript test, it isn't guaranteed.

CLI behavior tests — the bun scripts under `scripts/test-cli-*.ts`, run by the workflows' `cli` job — form the second layer, verifying that the command-line tools produce correct output structure, **reject malformed source with the right error**, and that options like `--coverage`, `--output=json`, `--source-map`, and `--timeout` work end-to-end. These tests run in CI on every pull request that changes a file they read ([which jobs a pull request runs](build-system.md#which-jobs-a-pull-request-runs)).

Pascal unit tests (`*.Test.pas`) exist as a tertiary layer for behavior that cannot be reached through script code or other documented user-facing entry points. Even there, prefer stateless, repeatable input/output checks over tests that are tightly coupled to incidental implementation structure.

## How the GocciaTestRunner Works

The `GocciaTestRunner` program:

1. Scans the provided path for `.js`, `.jsx`, `.ts`, `.tsx`, `.mjs`, and `.mts` files. While it walks a directory it skips every subdirectory named `node_modules`, `helpers` or `fixtures`: a committed `node_modules` tree is a module-resolution fixture the suites beside it import (see [Module Resolution](module-resolution.md)), and `helpers/` and `fixtures/` hold the modules and data the tests beside them import or read, some of them made to fail on load ([Helpers and fixtures](#helpers-and-fixtures)). A path given on the command line is taken as it is: a file in one of them runs when named, and a directory named is walked, though its own subdirectories with those names are still skipped.
2. For each file, on a thread of its own (at most `--jobs` at once), creates a fresh `TGocciaEngine` (`Goccia.Embed`) with the capability set its options and `goccia.json` resolve to, applies source type from CLI/config or `.mjs`/`.mts` inference, prepares the host (`TGocciaEngine.PrepareHost`: console, timers, web APIs and the `goccia:*` modules, and the `FFI` global when that set grants `ffi` through `--allow-ffi` or the `permissions` block of the file's `goccia.json`), injects `--global`/`--globals`, and installs the testing API (`InstallTestingAPI` in `Goccia.HostAPI`).
3. Loads and runs the source (`TGocciaEngine.Run`). The testing prelude calls each test function through the host, so `--max-stack` counts from the test function's frame. Under `--test-timeout` it runs each test's body from the file's event loop, so a test and the work it waits for can make as many nested calls with the option as without it ([Engine: GocciaTestRunner](engine/README.md#gocciatestrunner) has the order this gives a test's jobs). A test whose promise nothing left can settle fails alone once the event loop has nothing more to run: the loop tells the prelude (`work.stalled` in `Goccia.HostAPI`), which fails that test and goes on ([Async Tests](testing-api.md#async-tests-promises)). After the suites, the runner waits for the work the tests left pending, such as a timer the file's own `afterAll` set, and an exception that work throws, or a rejection it leaves unhandled, fails the file.
4. Executes the script — `describe`/`test` blocks register themselves during execution. Nested `describe` blocks are supported; suite names are composed with ` > ` separators (e.g., `"Outer > Inner"`). Every `describe` has its function called once the script and the work it left have run ([ADR 0392](adr/0392-describe-callbacks-run-after-the-file-and-an-async-one-is-awaited.md)), `describe.todo` and `describe.skip` included, and a todo or skipped suite's state reaches the tests nested in it as Vitest's collector passes it on ([Focus, Placeholders, and Parameterized Tests](testing-api.md#focus-placeholders-and-parameterized-tests)).
5. `RunTests` executes all registered tests, reconciles snapshots through the
   installed host, and collects results.
6. Frees the file's engine (`TGocciaEngine.Destroy`), and its heap with it, on the thread that ran the file. Every file starts on a fresh heap; there is no collection between files.
7. Aggregates pass/fail/skip counts across all files.
8. Prints a summary with total statistics and a `Failed Tests:` line that names each failure, a test's or a file's, with the text of the JSON report's `failedTests`. A file that failed outside a test, such as a `describe` callback that threw or timed out (`Describe "broken": Error: in the describe`), a top-level throw or rejection, a parse error, a failed import or a spent limit, is named there whether or not any test ran. A file with no test and no failure adds nothing to the line.

## CLI Behavior Tests (CI Integration)

The CLI behaviour tests are the checks `scripts/run-cli-checks.ts` lists, mostly bun scripts under `scripts/test-cli-*.ts`. Both workflows' `cli` jobs run them through it: `pr.yml` on every pull request that changes a file the job reads ([which jobs a pull request runs](build-system.md#which-jobs-a-pull-request-runs)), and `ci.yml` on `main`, tags and dispatched runs. A new top-level script goes into that runner's list; `bun run scripts/run-cli-checks.ts <name>` runs one check. Each check in that list names the built programs it runs, from `PROGRAMS` in [`scripts/test-cli/binaries.ts`](../scripts/test-cli/binaries.ts); before starting any check, the runner lists those that are not built with the `lwpt build` command that writes them, and stops. Both `cli` jobs run the job's TypeScript scripts under the latest Bun release (`setup-bun` without a `bun-version`), so run a new or changed check under that release before pushing: an older Bun can behave differently (`readdirSync(dir, { encoding: "buffer" })` returns `Uint8Array` entries under 1.3.14 and `Buffer` entries under 1.5.0, so `name.toString("hex")` prints decimal bytes under the first and hex under the second). They assert on command output, exit codes, and error envelopes rather than internal state, catching regressions in the user-facing interface. `test-cli-parser.ts` and `test-cli-lexer.ts` specifically own the parser/lexer **rejection** paths (malformed source must fail with the correct `SyntaxError` and envelope) that the JavaScript suite cannot express.

**What the CLI tests cover:**

| Area | What is checked |
|------|----------------|
| GocciaTestRunner JSON output | `--output=<file>` writes valid JSON with a `totalFiles` field to a file; `--output=json` emits the same envelope to stdout and suppresses the human-readable summary; `--output=compact-json` emits the same stdout envelope without `build`, `memory`, `stdout`, or `stderr` |
| GocciaTestRunner coverage | `--coverage` prints summary; `--coverage-format=lcov` and `--coverage-format=json` write valid output files; branch coverage includes `BRDA`/`BRF` entries |
| GocciaTestRunner snapshots | External and inline creation, comparison and update; exact Vitest formatting; local/CI obsolete behavior; update aliases; stdin restrictions |
| GocciaRunner JSON output | `--output=json` envelope includes aggregate `ok`, `output`, `stdout`, `stderr`, `build`, `timing`, `memory`, `workers`, and per-input `files[]` entries with `fileName` and `result`; `--output=compact-json` emits the same envelope without `build`, `memory`, `stdout`, or `stderr` (the normalized `output` array and structured `error` are preserved) |
| GocciaBenchmarkRunner JSON output | `--format=json` writes the same JSON envelope as `GocciaRunner` and the test runner; `--format=compact-json` emits the same envelope without `build`, `memory`, `stdout`, or `stderr` at the top level or per-file |
| GocciaRunner error display | Syntax errors show source context, caret, and suggestions |
| GocciaRunner coverage | `--coverage` summary, lcov/json file output, Istanbul's statement, line, branch (`if`, `cond-expr`, `binary-expr`, `switch`, `default-arg`) and function definitions, JSX positions |
| GocciaRunner source maps | `--source-map` writes valid source map JSON; rejects stdin without explicit path |
| Numeric separator rejection | Trailing, leading, consecutive separators and invalid positions produce errors |
| Timeout handling | `--timeout` produces `TimeoutError` in JSON output |
| Permissions and limits | `test-cli-permissions.ts`: the `--allow-*`/`--deny-*` grammar, deny-by-default, config `permissions` blocks, what each binary honors, `--max-*` units, and the removed flags and keys exiting `2` with their replacement |
| Global injection | `--global`, `--globals` file/module injection, collision detection |
| Stdin smoke tests | Piped input executes correctly |
| GocciaBenchmarkRunner output | `--format=json` produces valid JSON with benchmark structure |
| Engine faults | `test-engine-faults.ts`: every application, built with the fault-injection hook (`lwpt build $(python3 scripts/lwpt-flags.py --names faults)`, `Goccia.FaultInjection`), stops on a real fault (an access violation, a failed assertion, an invalid pointer, a stack overflow, a failed engine check) in guest code, at startup, while compiling, in a worker's cleanup and as it ends: exit `70`, the two `Engine fault:` lines, no summary or JSON report, no `catch` or later job run and, in the test runner, no further file in either `--jobs` shape, not even while a blocked stderr holds up the report, with a closed or full stderr pipe too; `GocciaFuzzHarness` reports the fault as its finding with exit `1`; the shipped binaries carry no trace of the hook (see [Every application stops on an engine fault](adr/0201-every-application-stops-on-an-engine-fault.md)) |
| Differential suites | `test-cli-differential.ts` runs each `scripts/differential/` suite under GocciaScript and the external runtimes its classification names, requiring them to agree on failed-test **name** sets and counts; vitest gates the testing-API suites (matchers, lifecycle, mocks) and bun gates the language ones, with bun advisory on matcher and lifecycle suites, skipped outright on mock suites, and `*.goccia.test.js` suites run under GocciaScript alone and must pass outright; a per-file timeout counts as a divergence. See [Differential Testing](differential-testing.md) |

`test-examples.ts` runs the programs of [`examples/`](../examples/README.md), which the website shows, and compares what they print. This table is non-exhaustive — the checks `scripts/run-cli-checks.ts` lists are the source of truth. The intent is to check all CLI options, all parser/lexer error paths, and all output-format correctness. To add a new check, add a case to the matching `scripts/test-cli-*.ts` (parser/lexer rejection → `test-cli-parser.ts` / `test-cli-lexer.ts`; CLI flags/output → `test-cli.ts` / `test-cli-apps.ts`); the `cli` job already invokes these scripts, so no workflow change is needed. In [`test-cli-apps.ts`](../scripts/test-cli-apps.ts), put each new check, its fixture setup included, in a named `section()` call: `bun run scripts/test-cli-apps.ts --section=<text>` runs only the sections whose name contains the text, and `--list` prints the names. `test-cli-apps-selection.ts` fails the `cli` job when the selection logic breaks, or when code outside a section prints or throws during a selection. A check starts its children through [`scripts/test-cli/spawn.ts`](../scripts/test-cli/spawn.ts), not through `Bun.spawnSync`, Bun's own `$` or `child_process`: its `spawnSync` takes `Bun.spawnSync`'s command array and options, except `stdio` and `maxBuffer`, but reads each stream from a file after the child has exited, because under Bun 1.3.14, which a local run may still use, `Bun.spawnSync` with piped streams can return a child's own exit code with empty output (upstream names 1.4.0 as the release that fixed it). The module's header has the mechanism, the upstream report and where it was counted ([#2945](https://github.com/frostney/GocciaScript/issues/2945)). The module also notes each run, and a failing check prints the last ones (command line, exit code, signal, the byte counts of both streams, stderr), so an empty stream shows as `stdout 0 bytes` beside the exit code; its header says how each kind of check gets that report. `test-cli-spawn.ts` tests the module and reads the source of every `scripts/test-*.ts` harness and `scripts/test-cli/` module: it fails when one starts a child one of those other ways, or has more `Bun.spawn` calls than `recordSpawned` calls (a child a check does not judge, such as a lock-holding fixture, is named in the scan). It does not read the modules a harness loads: `scripts/benchmark-ab.js`, which `test-benchmark-ab.ts` loads, uses `child_process` and reads its child's report from a file.

A check that some work does not grow too fast with its input does not time one run against a fixed number of milliseconds: a busy runner holds single runs up, and on the hosted macOS Intel runner one parse that usually took about 300 ms took more than 1,000 ms in 1 to 2.5 per cent of its runs, alone and beside the CLI checks it ran with, while doing the same work ([#3168](https://github.com/frostney/GocciaScript/issues/3168)). It counts the work instead where the engine reports a count for it (`--profile=compile` counters, as `verifyArrowProbeBound` in `test-cli-profiling.ts` does), or times two sizes in one process, the smaller worked as many times over as it is smaller so that both take about as long on linear work, in rounds that alternate which goes first, and reads twice from the rounds how much longer the larger size took: the fastest of each size compared, and the median of the ratios inside the rounds. Both must be within a bound set between the largest ratio the current engine gave and the smallest the regression it guards against gave (measure both for a new bound), since a held-up runner can put either one on the wrong side of it. While they are not, the check times the two sizes in another process, up to eight in all, and reads the rounds of all of them together, so one held-up process rarely fails it and no later process passes it alone ([#3833](https://github.com/frostney/GocciaScript/issues/3833)). [`scripts/test-cli/growth.ts`](../scripts/test-cli/growth.ts) does that for any work a check gives it as a module, timing only the work, with the inputs of both sizes made before the clock starts, and prints the times it measured when it passes: `test-cli-parser.ts` gives it goccia:ast parses of nested types, `test-cli.ts` gives it passes that build a `Map` or a `Set` of BigInt keys and look each key up, a BigInt's text in three radixes and its reading, the join of a nested array, `Intl.ListFormat`'s `formatToParts` and imports of modules that each hold one class of many private names, and `test-cli-profiling.ts` gives it imports of modules whose names are built to collide under a fixed hash, a `work` that returns a promise (`async: true`), which the timing awaits. The same rounds compare two ways of doing one piece of work where a change keeps a cost out of one of them: `test-cli.ts` times `Intl.DateTimeFormat` calls on one formatter against the same calls on nine formatters in turn, more than the engine keeps open, and judges them by the fastest of each in one process. A wall-clock timeout then only guards against a hang.

## Pascal Unit Tests (Tertiary)

Pascal unit tests are the tertiary testing layer for low-level internals that are difficult to validate through JavaScript alone (e.g., data-format parsers, numeric conversion, coverage bookkeeping, and the snapshot store). They live beside the unit they test as `*.Test.pas` under `source/units`, `source/shared` and `source/app`. Some examples:

| Test File | Tests |
|-----------|-------|
| `Goccia.Lexer.Test.pas` | Hashbang handling, Unicode line terminators in comments, identifier and keyword tokenization |
| `Goccia.TOML.Test.pas` | `TGocciaTOMLParser.ParseDocument` scalar and array kinds, CRLF normalization in multiline strings, Unicode escapes and keys |
| `Goccia.YAML.Events.Test.pas` | `TGocciaYAMLEventParser` event streams for anchors, flow pairs, explicit keys and node properties, CRLF breaks, surrogate-pair escapes, directives and error positions |
| `Goccia.NumberConversion.Test.pas` | `ToUint32`, `ToInt32`, `ToUint16`, `ToUint8Clamp` and float32 rounding |
| `Goccia.Coverage.Test.pas` | `TGocciaCoverageTracker.MergeFrom` summing statement, branch and function hits by location, the line count as the most among the statements starting on a line, Istanbul's ordering of sites, and report path keys |
| `Goccia.Builtins.Testing.Snapshots.Test.pas` | Snapshot creation, comparison, update and pruning in each update mode |

Each is a standalone program. `lwpt test` compiles and runs all of them, or the files it is given, and checks the temp folder:

```bash
lwpt test source/units/Goccia.Coverage.Test.pas
lwpt test
```

### Pascal Test Framework

Pascal tests use `TestingPascalLibrary.pas` from lwpt's `testing` package, which provides a `TTestSuite` base class and a generic `Expect<T>` fluent assertion API. `TTestSuite`'s `AfterEach` hook runs once after every test whose `BeforeEach` succeeded, even when the test fails an assertion or raises an exception; the test's own failure is reported, with "(AfterEach also failed: ...)" after it when `AfterEach` raises too, while an exception from `AfterEach` after a passing test fails that test, and a failing `BeforeEach` skips both the test and `AfterEach`. An object not derived from `Exception` raised in a test still runs `AfterEach` before stopping the run. `AfterAll` runs once after every suite whose `BeforeAll` succeeded, whether the test loop completes normally or raises, and is not called again if `AfterAll` itself raises; when a test's raise is stopping the run and `AfterAll` raises too, `AfterAll`'s exception is the one that leaves the run; a failing `BeforeAll` skips both the suite's tests and `AfterAll`, and an exception from `BeforeAll` or `AfterAll` stops the run. A minimal suite looks like this:

```pascal
type
  TMyTests = class(TTestSuite)
    procedure TestSomething;
    procedure SetupTests; override;
  end;

procedure TMyTests.SetupTests;
begin
  Test('should do something', TestSomething);
end;

procedure TMyTests.TestSomething;
begin
  Expect<string>(Name).ToBe('hello');
  Expect<Double>(Total).ToBe(42);
  Expect<Integer>(Length(Params)).ToBe(2);
  Expect<Boolean>(Found).ToBe(True);
end;
```

#### Generic Assertions

The primary assertion API uses a standalone generic `Expect<T>` function that returns a `TExpect<T>` record:

| Usage | Description |
|-------|-------------|
| `Expect<string>(actual).ToBe(expected)` | String equality |
| `Expect<Double>(actual).ToBe(expected)` | Double equality (exact) |
| `Expect<Integer>(actual).ToBe(expected)` | Integer equality |
| `Expect<Boolean>(actual).ToBe(True)` | Assert value is `True` |
| `Expect<Boolean>(actual).ToBe(False)` | Assert value is `False` |

On failure, `ToBe` produces descriptive messages like `Expected "hello" to be "world"` or `Expected 3.14 to be 2.71`. Strings of every kind (`string`, `AnsiString`, `WideString`, `ShortString`) appear in full. The RTL's `Exception` stores its message as an `AnsiString` in the system code page, which is UTF-8 on every platform, so only a lone surrogate changes, to U+FFFD.

`TTestSuite` also provides a `Fail(Message)` method to force a test failure with a custom message.

`lwpt.toml` compiles `Goccia.TestSupport` into every test program (`-Fa` in the `[test]` flags), so a test does not list it. It brings the text encoding the applications use, `cthreads`, and the detail line below a failed test's message.

#### Temp Directories in Pascal Tests

A test that needs files in the temp directory makes its directory with `CreateUniqueTempDir('<prefix>')` from `TestingPascalLibrary.FileSystem`, or names a single file with `UniqueTempFileName('<prefix>')`; never with `Random`, the process id alone or `GetTempFileName`. On Linux and macOS `Randomize` seeds from the clock in whole seconds, so test programs started in the same second, such as two worktrees running their unit tests at once, draw the same numbers, and on Unix `GetTempFileName` gives every process the same first free name (`TMP00000.tmp`). The helpers name the path with the process id and a count of the names the process has tried, so no other running process picks it, and skip a path that is already there, a leftover from a run that died under a pid now reused; `CreateUniqueTempDir` claims its name with `CreateDir`. A test that must write elsewhere, such as `Goccia.Coverage.Test`'s source file in the working directory, puts the process id in the name.

A unit test program, one of the `*.Test.pas` programs built on `TestingPascalLibrary`, leaves nothing in the temp folder. A test in one removes the files it made by name, or a whole tree with `RemoveTempTree(<path>)` from `TestingPascalLibrary.FileSystem`, never with a listing of its own: without `faSymLink` in its attributes, `FindFirst` on Linux and macOS reads each entry through its link, so it leaves out a link whose target is gone, which keeps the directory, and reports a link to a directory as that directory, so a walk empties the target. `RemoveTempTree` removes a link as a link and returns `True` when nothing is left at the path; it removes nothing and returns `False` for a path that is not absolute, that is a root or that has a `.` or `..` among its names, and returns `True` for an empty path, which names nothing. `lwpt test` runs each program with `TEMP`, `TMP` and `TMPDIR` naming an empty directory of its own, which Free Pascal's `GetTempDir` reads, and fails one that leaves anything there (`fail-on-leftovers` in `lwpt.toml`).

#### FPC 3.2.2 AArch64 Compiler Bug

`Expect<T>` is intentionally a **standalone generic function** (not a method on `TTestSuite`) and `TExpect<T>` is a **record** (not a class). This design works around a known FPC 3.2.2 AArch64 compiler crash: when a class with a generic method is inherited across compilation units, the compiler raises an internal `EAccessViolation`. The standalone function + record pattern avoids this entirely while preserving the fluent `Expect<T>(...).ToBe(...)` syntax.

### NaN Checks in Pascal Tests

`Expect<Double>(actual).ToBe(expected)` compares exactly, so it cannot assert NaN. Test NaN with `Math.IsNaN`:

```pascal
Expect<Boolean>(Math.IsNaN(Value)).ToBe(True);
```

**When to write Pascal unit tests vs JavaScript tests:**

- **JavaScript tests** (preferred) — For any behavior observable from script code. This is almost everything.
- **Pascal unit tests** — Only for internal implementation details not reachable from script code (e.g., the coverage tracker's merge of per-thread hit counts).

## CI Integration

GitHub Actions CI (`.github/workflows/ci.yml`) runs on push to `main`, unless the push changes only the website or documentation ([which merges start it](build-system.md#which-merges-start-ci-and-engine)), and on tags, with a post-build job fan-out plus release packaging. Its first job, `supersede`, cancels any in-flight `main` run whose commit is an ancestor of the pushed commit, or its own run when a newer `main` commit is already being tested; tag and dispatched runs are never cancelled. See [Build System](build-system.md#ciyml--push-to-main--tags) for the rules.

```text
supersede → build → test         → artifacts (main), release → homebrew (tags)
                   → awfy         →
                   → jetstream    →
                   → web-tooling  →
                   → benchmark    →
                   → cli          →
                   → test262 → test262-merge
supersede → wasm (its own build) → release → homebrew (tags)
test-structure (no build)
```

**`build`** — Installs FPC 3.3.1 (the build `toolchain.lock` pins) through `frostney/fpc-toolchain`, which ships every target for its runner's host: only the Darwin targets need a macOS runner, and the Linux and Windows targets cross-compile on Linux. It builds all binaries for its target and uploads them as intermediate artifacts. **`test-structure`** runs `scripts/check-test-structure.ts`, `scripts/check-fault-guards.ts` (every catch-all exception handler in `source/engine`, `source/units`, `source/app` and `source/library` re-raises, tests for an engine fault, or says in a `fault-guard:` comment why it does neither), `scripts/check-char-set-tests.ts` (in `source/`, no set literal after `in` that holds `'?'`, a range over it or a character above U+007F, and no `LastDelimiter` or `IsDelimiter` call), `scripts/check-runtime-suggestions.ts` (the engine still throws the message of every row in GocciaRunner's runtime suggestion table, [Errors — Runtime suggestions](errors.md#runtime-suggestions)), `scripts/generate-windows-manifest.js --check` (the committed Windows manifest resource is what its generator writes, [Tooling — Windows Paths of 260 Characters and More](contributing/tooling.md#windows-paths-of-260-characters-and-more)) and the report-publishing helper tests without a build.

**`test`** (needs build, all platforms) — Downloads pre-built binaries, runs all JavaScript tests, and compiles and runs all Pascal unit tests with `lwpt test --mode release`, which fails a program that leaves anything in its temp folder. Outputs JSON files via `--output=<file>` for CI timing comparison. On Windows, whose runners enable long paths, `GOCCIA_REQUIRE_LONG_PATHS` makes the package store's deep-directory test fail, rather than skip, when a program is not long-path aware. A further Windows step turns the policy off, runs the package store's tests with `GOCCIA_EXPECT_NO_LONG_PATHS`, which checks that Windows creates a file at a path of 259 characters and refuses one of 260 and that the store takes and refuses the same, and turns the policy back on. The job then runs the three data-format compliance suites, which take seconds each, even when a step before them failed:

- **TOML** — `GocciaTOMLComplianceRunner` over the exact pinned `toml-test` checkout, relying on the runner exit status. CI performs only lightweight validation of the report envelope before uploading it.
- **YAML** — `.github/scripts/run-yaml-compliance.sh`, which checks out the pinned `yaml-test-suite`, runs `GocciaYAMLComplianceRunner` and relies on its exit status, then uploads the report.
- **JSON5** — verifies that the committed generated parser suite names the pinned JSON5 revision, and runs it together with the local stringify suite in `GocciaTestRunner`. CI relies on TestRunner's exit status and performs only lightweight validation of its JSON report before upload.

**`wasm`** (needs supersede, builds its own modules, ubuntu-latest x64 only) — Builds ICU for WebAssembly or restores it from its cache, builds `GocciaRunner` and `GocciaTestRunner` as `wasm32-wasip1` modules with ICU linked in, and runs every JavaScript test file on them under Node's `node:wasi`, with ICU's data offered, against `tests/wasm-known-failures.txt` ([WebAssembly](webassembly.md#testing)). `pr.yml` runs the same build and test steps; only `ci.yml`'s job uploads the modules, which the tagged release and the nightly publish.

**`test262`** (needs build, ubuntu-latest x64 only, **non-blocking**) — Runs the official conformance suite in four shards, from the shared pin in `scripts/test262-suite-sha.txt`; `test262-merge` merges the shards, uploads the JSON report, and saves a `main` baseline cache for PR deltas. The run step is `continue-on-error: true` so known steady-state conformance failures do not block unrelated work; the downstream PR comment still gates regressions against the cached main baseline. **See [test262.md](test262.md) for the harness contract** and [Build System](build-system.md#ciyml--push-to-main--tags) for the workflow wiring.

**`awfy`** (needs build, ubuntu-latest x64 only) — Runs the pinned AWFY JavaScript report set from `perf/awfy/manifest.json` under Goccia with its JIT and as the interpreter (`GOCCIA_JIT=0`), QuickJS, `node --jitless`, JavaScriptCore with its JIT off and on (`jsc --useJIT=false` and `jsc --useJIT=true`, from Ubuntu's `libjavascriptcoregtk-bin`), and the latest Node Current release resolved at workflow time with six interleaved warm samples per engine. Uploads the normalized `awfy-report` artifact; on `main`, publishes the compressed report plus daily pointer to the `awfy/` Vercel Blob namespace when `BLOB_READ_WRITE_TOKEN` is configured.

**`jetstream`** / **`web-tooling`** (ubuntu-latest x64 only) — A `*-plan` job reads the workload matrix from the lane's manifest, `*-workload` runs each workload against the built binaries, and the final job merges the reports. See [JetStream 3](benchmarks.md#jetstream-3-reference-lane) and [Web Tooling](benchmarks.md#web-tooling-goccia-lane).

**`benchmark`** (needs build, all platforms) — Downloads pre-built binaries and runs all benchmarks for one round, which shows each still runs on every target. The PR workflow's same-runner comparison is what measures them.

**`cli`** (needs build, all platforms) — Downloads pre-built binaries, builds the FFI fixture library, and runs the [CLI behavior tests](#cli-behavior-tests-ci-integration) via Bun through `scripts/run-cli-checks.ts`, whose list is their inventory. It runs them three at a time, each in a process of its own, and prints a check's output once it finishes. On Linux and macOS, `test-cli-permissions.ts` fetches a name only the hosts file lists and `scripts/fetch-e2e.sh` an IPv6-only one, both of which the job adds first. The x86-64 Linux leg also runs the pinned es-toolkit compatibility probes and uploads their classified JSON report. Windows runs additionally assert that `GocciaRunner` does not link against OpenSSL DLLs.

**`artifacts`** (needs test + awfy + jetstream + web-tooling + benchmark + cli, `main` only) — Uploads release binaries after all checks pass. `test262` is **not** a gating dependency — failing tests there cannot block a release.

**`nightly`** (`.github/workflows/nightly.yml`) — Runs on a schedule, every three hours. It takes the newest `CI` run that succeeded on `main`, for a push or started by hand, and publishes that run's builds as the `nightly` prerelease when its commit is ahead of the one the last nightly was built from, or has diverged from it after a rewritten `main`; when nothing new has passed, or the run's one-day build artifacts have expired, it publishes nothing. "Run workflow" on `main` publishes the newest passing build at once. A missing target artifact fails the job and leaves the existing release in place. It needs the whole run to succeed, so `test-structure` and `test262-merge` gate it as well: failing test262 tests do not fail `test262-merge`, but a missing or timed-out shard does. See [Build System](build-system.md#ciyml--push-to-main--tags).

**`gc-stress`** (`.github/workflows/gc-stress.yml`) — Runs every Sunday and on demand. `scripts/engine/gc-stress-ci.py` runs GocciaScript's tests, the GC regression scripts and the GC-sensitive part of test262 plainly and [under GC stress](garbage-collector.md#gc-stress-and-verification), with the same release binaries. A test that passes plainly but fails under stress fails the job, and so does a `tests/` file that fails plainly, which the job could not check. A scheduled or `main` run with a stress failure opens or updates one tracking issue; a run on any other branch only prints what it would file. See [Tooling — GC stress](contributing/tooling.md#gc-stress).

**`live-fetch`** (`.github/workflows/live-fetch.yml`) — Runs daily and on demand on macOS. It downloads the nightly macOS arm64 build and runs `scripts/check-live-fetch.js`, which fetches the first 40 pages of the project's sitemap one after another, each with a 15-second deadline; any GET that does not complete fails the job. It is the only check of fetch over SecureTransport against a real HTTPS server, because a macOS runner cannot be made to trust a local fixture's certificate without a person approving it. It is not a pull-request gate, because it depends on the network and on the live site.

**`release`** (same gates, tags only) — Packages and publishes release archives. `homebrew` then moves the Homebrew tap's formula to the release ([CI Integration](build-system.md#ci-integration)).

The `test`, `awfy`, `jetstream`, `web-tooling`, `benchmark`, `cli`, and `test262` lanes run in parallel after `build`. Every lane reuses the already-built binaries from the matrix build artifacts instead of installing FPC again, so platform-specific issues are caught on the same Linux, macOS, and Windows targets as the main test lanes (test262 runs on Linux only because its outcomes are platform-independent for this engine; AWFY, JetStream and Web Tooling run on Linux x64 only for now, and measuring them on the other shipped platforms is tracked in [#2102](https://github.com/frostney/GocciaScript/issues/2102)).

### PR Workflow (`.github/workflows/pr.yml`)

Runs for every pull request, including stacked PRs whose base is not `main`, on **ubuntu-latest x64 only**. Each job runs when the pull request changes a file it reads, and is skipped otherwise ([which jobs a pull request runs](build-system.md#which-jobs-a-pull-request-runs)):

```text
build → test, boot-timing, benchmark*      → timing comment (benchmark* also → benchmark comment)
      → awfy-report*                        → AWFY Results comment
      → jetstream-report*                   → JetStream comment
      → web-tooling-workload → web-tooling-report → Web Tooling comment
      → test262 → test262-merge             → test262 comment
      → cli
docs, test-structure, website, wasm, win32-link (independent of build)  * also needs build-main, a build of the main commit the PR is merged into
```

`build` also runs the official YAML suite on the binaries it built (`.github/scripts/run-yaml-compliance.sh`). `docs` runs the Markdown lint and the `scripts/check-doc-*.ts` / `check-conformance-claims.ts` checks. `website` runs the website's own checks ([Build System](build-system.md#pryml--pull-requests)). `win32-link` cross-compiles the production programs ([Build System](build-system.md#pryml--pull-requests) lists them) for `i386-win32` when a change can alter what one links, so a linked toolchain object the SafeSEH manifest has not reviewed fails the pull request rather than `main`.

The PR workflow also runs the pinned es-toolkit compatibility probes in the Linux `cli` job and retains the classified JSON report. It posts a **Suite Timing** comment with expandable test-runner and benchmark summaries. Each summary shows timing, top-level GocciaScript GC metrics, and selected FreePascal heap allocation metrics. GC memory rows aggregate the per-file engines' heaps: collections and allocated bytes are summed over the files, in a parallel run live bytes add up across files and the peak is the largest `--jobs` files' peaks together, while in a sequential run the peak is the largest file's and the live bytes are the last file's (`AggregateMemoryStats` in `Goccia.CLI.FileEngine`). Freeing a file's engine and its heap at the end of the file is not counted as a collection. The comment hides negative FreePascal heap free-space deltas because they are valid allocator diagnostics but are noisy in a PR summary. The benchmark summary describes the PR build in the comparison's report ([`scripts/benchmark-ab.js`](../scripts/benchmark-ab.js)), where each file ran in a process of its own: its duration is one pass, each file's median run one after another, its GC rows sum the files' collections and allocated bytes and take the largest file's live and peak bytes, it has no FreePascal heap rows, and a row counts the files not measured in time. See [benchmarks.md](benchmarks.md#pr-benchmark-comparison) for details on the benchmark comparison format.

The **AWFY Results** comment posts median timings, a PR-vs-main Δ for each Goccia mode, and geomean ratios for the pinned AWFY report set under the main and PR Goccia builds, each with its JIT and as the interpreter (`GOCCIA_JIT=0`), QuickJS, `node --jitless`, JavaScriptCore with its JIT off and on, and the latest Node Current release. The underlying `awfy-report` artifact keeps the six raw interleaved samples per engine, each with its warm-up times, measured window and place in the engine order, min/max/CV, environment metadata, and first-class failure outcomes.

The **test262 conformance comment** posts a non-blocking summary using the [`actions/github-script`](https://github.com/actions/github-script) pattern, marker `<!-- test262-results -->`. The markdown is generated by `bun scripts/run_test262_suite.ts --comment <results.json> <baseline.json|->`. It contains:

- A **per-category breakdown table** (run / passed / Δ pass / failed / timeouts / Δ timeout / wrapper-infra / pass-rate / Δ rate) for each top-level category the run covered ([test262.md](test262.md#test-corpus)), plus a totals row and one row per mode (`non-strict runs`, `strict runs`). Every count is a count of runs: an unflagged test file runs once in each mode ([test262.md](test262.md#strict-mode)).
- A **wrapper-infra-failure top-line warning** when non-zero (gates the run as untrustworthy).
- An **Areas closest to 100%** table listing the three test262 directories (keyed by the first two path components, e.g. `built-ins/Math`, `language/expressions`) with the highest pass rate, filtered to areas with **at least 25 attempted runs** and **below 100%**.
- When a `main` baseline is cached, **Δ vs main** columns show absolute count delta and percentage-point delta. Deltas below ±0.05pp render as `±0pp` to keep the table readable.
- A collapsible **Per-test deltas** section listing newly-passing, newly-failing, newly-timed-out, and no-longer-timed-out runs, each named `<test id> (<mode>)`. Runs compare by test ID and mode, so a strict-only PASS → FAIL fails the gate like any other.
- A **grading-contract note** when the cached baseline's `run.gradingContract` differs from the run's. PASS → FAIL transitions are then listed but do not fail the gate, because the runner's grading moved them, not the engine; see [test262.md](test262.md#updating-the-contract).

The website compatibility dashboard at `/compatibility` reads main-branch test262 reports from Vercel Blob at request time with CDN caching. Main CI publishes future dashboard points directly, and `cd website && bun run backfill-test262` can seed historical days from retained artifacts or fresh historical reruns. Website builds do not download artifact ZIPs or bake test262 data into the deployment. This keeps the public pass-rate timeline and group coverage tables tied to generated CI data rather than hand-maintained percentages.

Weekly crons open (or update) a single PR every Monday with the latest upstream SHA so pins don't go stale:

| Suite | Workflow | Schedule | Pin location |
|-------|----------|----------|--------------|
| test262 | `test262-bump.yml` | 06:00 UTC | `scripts/test262-suite-sha.txt` |
| toml-test | `toml-test-bump.yml` | 06:30 UTC | `tests/compliance/toml-test.pin` |
| json5 | `json5-test-bump.yml` | 06:45 UTC | `tests/compliance/json5.pin` and `tests/built-ins/JSON5/upstream-parse.js` |
| yaml-test-suite | `yaml-test-bump.yml` | 07:00 UTC | `tests/compliance/yaml-test-suite.pin` |

Each workflow reuses a fixed branch (`chore/<suite>-bump`), so an unmerged PR is updated in place rather than replaced. See [test262.md](test262.md) for details on the test262 harness contract.

### Running test262 locally

```bash
lwpt build test262runner
./build/GocciaTest262Runner \
  --suite-dir=/path/to/test262 \
  --filter="built-ins/Array/*" \
  --output=results.json
```

The native runner accepts an existing checkout via `--suite-dir`; CI checks out
the SHA pinned in `scripts/test262-suite-sha.txt`. Every run takes UTC as its
local time zone and applies the corrections in `scripts/test262-patches` to the
checkout itself, so a run of a checkout at the pin grades as CI's does
whatever the machine's zone ([What a run pins](test262.md#what-a-run-pins)). `--filter` is a glob over
test IDs (paths under `test/`), matched against the whole ID and against every
part of it after a `/`, so `built-ins/RegExp/**` also selects
`annexB/built-ins/RegExp/…`. `*` stays within one directory, `**` crosses
directories, `?` matches one character, and a brace set `{a,b}` takes either
alternative: `--categories=built-ins,language
--filter='{built-ins/RegExp/**,language/literals/regexp/**}'` selects just
those two trees. Repeating `--filter` adds to the selection. A run whose filter and
categories select no test file exits 1 with an error instead of reporting an
empty run. Run
`./build/GocciaTest262Runner --help` for execution options including
`--categories`, `--max-tests`, `--jobs`,
`--timeout` (a duration such as `20s`), and `--max-memory` (a size such as `512MiB`). The TypeScript utility handles only
cross-shard merge, profile aggregation, and comment rendering.

## Coverage

The GocciaTestRunner and GocciaRunner support JavaScript source-level coverage reporting via the `--coverage` flag. Coverage tracks which statements, lines, branches, and functions of JavaScript source code are executed at runtime, over the entry file and every module it imports.

The definitions are **Istanbul's**, not those of any particular runtime: what counts as a statement, a line, a branch or a function, and how each is located and numbered, follow [istanbul-lib-instrument](https://github.com/istanbuljs/istanbuljs/tree/main/packages/istanbul-lib-instrument) (its code visitor), [istanbul-lib-coverage](https://github.com/istanbuljs/istanbuljs/tree/main/packages/istanbul-lib-coverage) (`FileCoverage`, `getLineCoverage`) and the `lcovonly` reporter of [istanbul-reports](https://github.com/istanbuljs/istanbuljs/tree/main/packages/istanbul-reports). Run on a CommonJS file, `nyc` and GocciaScript produce the same `lcov.info` records and the same `statementMap`, `fnMap`, `branchMap`, `s`, `f` and `b`, apart from the `SF:` path (see [Report Path Keys](#report-path-keys)). Two differences remain: the instrumenter's comment hints (`/* istanbul ignore next */`, `ignore if`, `ignore else`, `ignore file`) are not read, so hinted code is counted like any other ([#2186](https://github.com/frostney/GocciaScript/issues/2186)), and eval code is not covered.

### Usage

```bash
# Console summary (printed after execution)
./build/GocciaTestRunner tests --coverage

# lcov output (for Codecov, Coveralls, or genhtml)
./build/GocciaTestRunner tests --coverage --coverage-format=lcov --coverage-output=coverage.lcov

# JSON output (Istanbul's coverage map)
./build/GocciaTestRunner tests --coverage --coverage-format=json --coverage-output=coverage.json

# GocciaRunner also supports coverage
./build/GocciaRunner example.js --coverage
```

### What is Tracked

Locations are Babel's: line 1-based, column 0-based (in UTF-16 code units), end column exclusive. A counter runs each time execution reaches its site, so a loop statement's own counter runs once per entry and the statements in its body once per iteration. Istanbul instruments the whole file, so a function that is never called still lists its statements, with 0.

**Statements (`s`, `statementMap`):** one counter for each of

- an expression statement and `break`, `continue`, `debugger`, `return`, `throw`, `try`, `if`, `for`, `for...in`, `for...of` (including `for await`), `while`, `do...while`, `switch`, `with` and labeled statements (each label is a statement of its own);
- the initializer of each declarator that has one, located at the initializer: `let`, `const`, `var`, destructuring and `using` declarations, the declarators of a `for(;;)` head, and exported declarations;
- the value of each class property, located at the value and counted each time the field initializer runs (an instance field once per construction, a static field once);
- an arrow function's concise body, which Istanbul turns into `return <expression>`, located at the expression and counted on each call.

Function and class declarations, blocks, export wrappers, directives (`"use strict"`) and empty statements are not statements.

**Lines (lcov `DA:`):** `FileCoverage.getLineCoverage`. Each statement is taken at its start line, and a line's count is the **most** among the statements that start on it. Only those lines are listed: a line no statement starts on (the closing brace of a block, a blank line, the second line of a multi-line statement) has no record. `LF` is the number of listed lines, `LH` the number with a count above 0. So `const f = () => 1;` called five times from a `for...of` on the next line is `DA:1,5` (the declarator's initializer ran once and the arrow's body five times; the line takes the greater count) and `DA:2,5`.

**Functions (`f`, `fnMap`, lcov `FN:`/`FNDA:`):** every function declaration, function expression, arrow function, class method (the constructor, getters and setters included) and object method (getters and setters included); private methods are not listed, as in Istanbul, and neither are static blocks. `decl` is the identifier's location for a function declaration or expression that has one, otherwise the first character of the node; `loc` is the body; the count is the number of calls (a generator's, when its body first runs). Only a function declaration or expression with an identifier of its own has a name: any other function, an arrow bound to a `const` included, is named `(anonymous_<index>)` by its index in the file's function list, in source order.

**Branches (`b`, `branchMap`, lcov `BRDA:`):** each branch has a type, a `loc` and one location and counter per path.

| Type | Paths |
|------|-------|
| `if` | 2: the consequent (located at the whole `if` statement) and the alternate, which Istanbul counts without an `else` too (the empty block it adds has no location; its counter runs when the test is false) |
| `cond-expr` | 2: the consequent and the alternate of `? :` |
| `binary-expr` | one per leaf of a maximal chain of `&&`, `\|\|` and `??`: nested logical expressions flatten whatever their operator, and parentheses make no difference, so `(a && b) \|\| c` has the leaves `a`, `b` and `c`. A leaf counts how many times it was evaluated |
| `switch` | one per case clause, `default` included: the counter is the clause's first statement, so a fall-through into it counts |
| `default-arg` | 1 per default parameter or destructuring default, counted when the default value is evaluated |

**Parallel runs:** `--jobs=N` does not change any of these numbers. Each worker collects into its own tracker and the counts are added together at the end (statements, branches and functions are matched by location, since each worker meets them in its own order), so every count for a given run is identical whatever `--jobs` is set to.

### Output Formats

| Format | Flag | Description |
|--------|------|-------------|
| Console | `--coverage` | Summary table with statement, line, branch, and function totals printed to stdout after execution; with one file, its source with the count of each line a statement starts on (`!!` marks a listed line that never ran) |
| lcov | `--coverage-format=lcov --coverage-output=<file>` | The `lcovonly` tracefile, in its order: `TN`, `SF`, the `FN` lines, `FNF`, `FNH`, the `FNDA` lines, the `DA` lines, `LF`, `LH`, the `BRDA` lines, `BRF`, `BRH`, `end_of_record`. `BRDA:<line>,<branch>,<path>,<count>` carries the line the branch starts on and the branch's 0-based index in the file, and prints a count of 0 rather than a dash |
| JSON | `--coverage-format=json --coverage-output=<file>` | Istanbul's coverage map: per file, `path`, `statementMap`, `fnMap` (`name`, `decl`, `loc`, `line`), `branchMap` (`type`, `loc`, `locations`, `line`), `s`, `f` and `b`, keyed `"0"`, `"1"`, ... in the order Istanbul numbers its sites (source order, an enclosing site before the ones inside it). The alternate of an `if` without `else` has the empty location `{"start":{},"end":{}}`, as in Istanbul |

### Report Path Keys

Every file gets exactly **one** record per run, under one canonical path,
however it was reached. A file can enter a run by two routes at once — named on
the command line, and imported by another file — and each route knows it by a
different spelling: the command line supplies whatever the user typed, import
resolution produces an absolute path. Keying by the incoming spelling used to
split such a file into two records whose hits were never added together.

The canonical form, applied uniformly to the console summary, the lcov `SF:`
records, and the JSON keys and `"path"` fields:

- **repo-relative** when the file is under a repository root — the nearest
  ancestor directory holding a `.git` entry (a directory in a normal clone, a
  file in a linked worktree or submodule);
- **absolute** when the file is outside any repository;
- **`/` as the separator, on every platform**, including Windows.

Repo-relative is what the consumers want: Codecov matches report paths against
repository paths, so a build machine's absolute paths need a `fixes` mapping
while repo-relative paths match directly, and genhtml resolves relative paths
against its working directory. Forward slashes matter because imports resolve
through FPC's `ExpandFileName` — on Windows the raw paths carry backslashes,
which genhtml and Codecov commonly mishandle in an `SF:` record.

Canonicalization is textual (`ExpandFileName` plus the repo-root trim), so it
does not resolve symlinks: two spellings that differ by a symlinked ancestor —
macOS's `/var` → `/private/var`, say — still produce separate records. Reaching
the same file by two genuinely different real paths is not something normal
entry-plus-import runs do.

Paths with no on-disk backing are identities, not files — `<stdin>`, and
multifile section names such as `<stdin>[part1]` — and are left verbatim. Report
keys are never used to read source: the tracker remembers the native on-disk
path behind each key, so reports still render source when the process runs from
outside the repository.

### JSX Source Map Integration

Coverage of a file with JSX (a `.jsx` or `.tsx` file, or a `.js` or `.mjs` file that holds JSX) names the file's own lines and columns, in every report: lcov's `FN`, `DA` and `BRDA` lines and its totals, the JSON report's locations, and the summary with its line-by-line detail. The JSX transform collapses an element's text and line breaks onto fewer lines and rewrites its columns, so the compiler registers each statement, branch path and function of such a file through the transform's source map (`TGocciaSourceMap.Translate`), when it compiles the file, as it translates the positions of runtime errors and stack frames. A line that holds only JSX text has no statement, so it is no executable line, and every reported line is a line of the file. An imported file and a test file are reported the same way. A file without JSX has no map, so its report is what the parser's positions give.

### Architecture

Coverage is recorded by the interpreter, which counts the sites the compiler marks. With `TGocciaEngine.Coverage` set, `Goccia.Compiler` registers each Istanbul site of a covered source with the thread's `TGocciaCoverageTracker` (`Goccia.Coverage.pas`) and emits a counter instruction at it: `opCovStmt` at a statement (its `C` operand is the statement's index in the file's list), `opCovBranch` at the start of a branch path (`A` the path, `C` the branch) and `opCovFn` at the start of a function's body (`C` the function). Branches are registered with their type, location and the location of every path before their paths are emitted. The instructions do nothing in normal dispatch; with coverage on, `Goccia.VM`'s `Execute` runs every instruction through the coverage hook (`CovStep`), which counts these three. A coverage run takes neither `FastLoop` nor compiled code, and compiles every function eagerly (a lazily compiled function would not list its statements until it was called); without `--coverage` nothing is registered or recorded. No separate build is needed. Engine preludes (`<goccia:...>`) and eval code are not covered.

Locations come from the AST's source spans, converted to Babel's. The parser gives an operator expression (a binary or conditional expression, a call, a member access) the span of its operator or last token, so the compiler takes an expression's location as the extent of the node and its operands, parentheses included, as Babel's node covers them.

Data is collected by `TGocciaCoverageTracker`, a per-thread tracker holding, per file, the statement list (location and count), the branches (type, location, path locations and counts) and the functions, each with an index by location so that compiling a site again (the code of a `finally` block, which runs through two paths) finds the same counter. Each file's thread initializes its own instance and, when the file ends, merges it into the run's tracker via `TGocciaCoverageTracker.MergeFrom`, which adds the counts site by site, matched by location, because the indexes differ between threads. The lines, the totals and Istanbul's numbering of the maps are derived when a report is written (`LineCoverage`, `StatementOrder`, `BranchOrder`, `FunctionOrder`). Output formatting is in `Goccia.Coverage.Report.pas`, which writes the locations as they were registered: for a file with JSX they are already the file's own ([JSX Source Map Integration](#jsx-source-map-integration)).
