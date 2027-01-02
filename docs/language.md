<!-- doc-length-limit: 1080 -->
# Language

*GocciaScript's ECMAScript support: recommended defaults, compatibility flags, TC39 proposals, and conformance shims.*

## Executive Summary

- **Implementation vs profile** — GocciaScript implements core ECMAScript; modern recommended defaults are product policy rather than the language ceiling
- **Conformance evidence** — Generated test262 reports measure progress toward the [conformance target](../VISION.md#conformance); canonical prose links to current results instead of freezing a percentage
- **Compatibility paths** — Every standard core form disabled by the recommended profile has a targeted `--compat-*` path
- **Host exposure** — every realm has `eval`, but the host that the CLIs and `TGocciaEngine` install removes the global; only the `GocciaTest262Runner` conformance host keeps it, and it also exposes `evalScript` and `createRealm`
- **TC39 proposals and extensions** — The TC39 Type Annotations proposal uses types-as-comments semantics by default; GocciaScript's optional `--strict-types` extension adds runtime enforcement
- **Annex B policy** — Annex B is part of the test262 conformance target; new Annex B surfaces go behind a compatibility flag that the test262 runner turns on

GocciaScript implements ECMAScript with sensible recommended defaults that a host can change. Calling it merely a JavaScript-like subset is misleading: the engine's implemented language capability, its recommended profile, and its host APIs are separate dimensions. This document details what's supported by default, what lives behind compatibility flags, what is shimmed for legacy conformance, and the rationale for each decision. For current generated evidence, use the live [ECMAScript compatibility dashboard](https://www.gocciascript.dev/compatibility); for quick-reference tables of every feature and TC39 proposal, see [Language Tables](language-tables.md).

## Guiding Principle

> **A drop of JavaScript** — GocciaScript recommends the parts of JavaScript that lead to clear, predictable, and secure code by default. Legacy features that are error-prone, redundant, or security risks are off by default, behind compatibility flags or shims that a host turns on when its code needs them.

## Compatibility Flags

Compatibility flags are parser and runtime switches that turn on the parts of ECMAScript the recommended profile leaves out. They are supported customization, not escape hatches: a host that runs existing JavaScript, or a library that uses those forms, turns on the flags it needs, and the test262 runner turns on every flag in the table below. New code can start from the default forms, which the table lists beside each flag. Guidance for code that AI agents generate lives with the sandbox host, under [Permissions — Sandbox mode](permissions.md#sandbox-mode).

Annex B is part of the test262 conformance target, and new Annex B surfaces go behind an off-by-default compatibility flag; see [Annex B Web-Browser Legacy Features](#annex-b-web-browser-legacy-features).

| Flag | Enables | Recommended userland default |
|------|---------|--------------------------|
| `--compat-asi` | Automatic semicolon insertion | Use explicit semicolons |
| `--compat-var` | `var` declarations and ES script-global `var` binding behavior | Use `let` / `const` |
| `--compat-function` | `function` declarations and expressions | Use arrows, methods, accessors, and class methods |
| `--compat-non-strict-mode` | Script-source `with`, non-strict failed assignments, legacy `delete` return values, and sloppy ordinary-function `this` coercion | Use explicit property access, strict assignment/delete behavior, and explicit receivers |
| `--compat-arguments-object` | Implicit `arguments` objects; mapped semantics additionally require non-strict Script source | Use rest parameters |
| `--compat-loose-equality` | `==` and `!=` | Use `===` and `!==` |
| `--compat-label` | Labeled statements and labeled `break` / `continue` | Use helper functions or explicit state |
| `--compat-traditional-for-loop` | `for(init; test; update)` | Use `for...of`, iterators, or array methods |
| `--compat-for-in-loop` | `for...in` property enumeration | Use `Object.keys()` / `Object.entries()` with `for...of` |
| `--compat-while-loops` | `while` and `do...while` | Use `for...of`, iterators, or array methods when possible |
| `--compat-annex-b` | The Annex B globals `escape` and `unescape`, and HTML-like comments (`<!--` and `-->`) in Script code ([Annex B](#annex-b-web-browser-legacy-features)) | Use `encodeURIComponent` / `decodeURIComponent`, and `//` comments |

`--compat-non-strict-mode`, the mapped `arguments` object, and the global-object binding of a top-level `var` apply to script source only. An entry with a top-level `import` or `export` declaration is module source unless `--source-type=script` names it, so those behaviours do not apply to it; see [Entry source type](#modules).

Runtime type enforcement (`--strict-types`) is a GocciaScript extension separate from ECMAScript compatibility. The TC39 proposal gives annotations no runtime effect by default; the extension enforces supported annotations and inferred primitive contracts at runtime. It is not a static structural checker.

`--warning-unsupported-features` is also separate from ECMAScript compatibility. It changes parser diagnostics for disabled syntax from hard errors back into the historical warning/recovery path, but it does not enable `var`, `function`, loose equality, labels, legacy loops, `for...in`, or `with` semantics. Use the matching `--compat-*` flag when code needs those semantics.

## Supported Features

### Variables

- `let` — Block-scoped mutable variable.
- `const` — Block-scoped immutable binding.

```javascript
let count = 0;
const name = "Goccia";
```

### Functions

- Arrow functions by default (`function` keyword via `--compat-function`). A single parameter without parentheses is a name written bare before `=>`: a name in parentheses inside the parameter list, `((x)) => 1` or `((x), y) => 1`, or with a TypeScript assertion, `(x!) => 1`, `x! => 1` or `(x as T) => 1`, is a `SyntaxError` at the `=>`, as in V8 and TypeScript.
- Default parameters (including in destructured parameters).
- Rest parameters (`...args`).
- Destructuring parameters (array and object patterns with defaults).
- `fn.call()`, `fn.apply()`, `fn.bind()` for explicit `this` binding.
- `fn.length` — Number of formal parameters (before defaults/rest).
- `fn.name` — Function name (inferred for anonymous functions and classes from bindings, property keys, and unparenthesized identifier assignment and destructuring default targets; parenthesized targets such as `(x) = () => {}` and `[(x) = () => {}] = []` leave `name` as `""`).
- Type annotations on parameters and return types (proposal-compatible no-op semantics by default; with `--strict-types`, parameter, variable and return-type annotations are enforced — see [Type Annotations](#type-annotations-stage-1) below).
- `async`/`await` — Async functions return Promises; `await` suspends until the Promise settles (see [Async Functions](#async-functions) below).

```javascript
const add = (a, b) => a + b;
const greet = (name = "world") => `Hello, ${name}!`;
const first = ([head, ...rest]) => head;
add.name;   // "add"
add.length; // 2
```

### Async Functions

`async`/`await` syntax sugar for Promises is fully supported.

**`async` arrow functions:**

```javascript
const fn = async () => { return 42; };
fn(); // Returns a Promise that resolves to 42
```

**`async` methods in objects:**

```javascript
const obj = {
  async fetch() {
    return await fetchData();
  }
};
```

**`async` class methods:**

```javascript
class C {
  async method() {
    return await Promise.resolve(1);
  }
}
```

**`await` expressions:** Valid inside `async` functions and at the top level (ES2022+ top-level `await`). Suspends execution until the Promise settles; returns the fulfilled value or throws the rejection reason. A top-level `await` in module source, an entry file or an imported module, suspends the module and resumes in the job an `await` in an async function would (ES2026 §16.2.1.7.3.2 ExecuteModule). Script source has no top-level `await`. Anywhere else, in a function that is not `async`, a parameter default, a class field initializer or the top level of an explicit Script, an `await` that can only be the operator, as in `() => { await load(); }`, is a `SyntaxError` at that `await`. Where the source is not a module, `await` can also be a variable's name there, so `await (x)` calls it, and in `await !x` and `await /x/` the `!` and the first `/` go on after that name, so the `SyntaxError` is at a later token.

**Return semantics:** Async functions always return a Promise. If the body returns a value, the Promise resolves to that value. If the body throws, the Promise rejects.

**Unsettled top-level `await`:** A top-level `await` on a promise that nothing left in the run can settle fails the run with `TypeError: await: Promise did not settle after microtask drain`.

### Classes

- Class declarations and expressions.
- Constructor, instance methods, static methods.
- Getters and setters.
- Private fields, methods, accessors, and brand checks (`#field in obj`; in `this.#field in obj` the field's value is the property key).
- Static properties.
- Static blocks (`static { ... }`).
- Inheritance with `extends` and `super`.
- Decorators (see [Decorators](#decorators-stage-27) in TC39 Proposals below).

```javascript
class Counter {
  #count = 0;
  increment() { this.#count++; }
  get value() { return this.#count; }
}
```

### Expressions

- All arithmetic operators (`+`, `-`, `*`, `/`, `%`, `**`).
- All comparison operators (`===`, `!==`, `<`, `>`, `<=`, `>=`).
- Logical operators (`&&`, `||`, `!`).
- Nullish coalescing (`??`).
- Nullish coalescing assignment (`??=`).
- Logical assignment (`&&=`, `||=`).
- Optional chaining (`?.` for property access, computed access, and method calls).
- Bitwise operators (`&`, `|`, `^`, `<<`, `>>`, `>>>`).
- Ternary operator (`? :`).
- An arrow function is the operand of no unary or binary operator, `as`, `satisfies` and `is` included, nor a conditional's test, until it is wrapped in parentheses (`(() => {}) ? a : b`, `(() => {}) as F`), and no member access, call, optional chain or template continues a postfix `++` or `--`: `x++.y`, `x++[0]`, `x++()`, ``x++`t` `` and `x++?.y` are each a `SyntaxError`, as in ECMAScript ([ES2026 §13.14](https://tc39.es/ecma262/#sec-conditional-operator), [§13.4](https://tc39.es/ecma262/#sec-update-expressions)). At a line break the update ends ([ES2026 §12.10](https://tc39.es/ecma262/#sec-automatic-semicolon-insertion)): a `[`, a `(` or a template on the next line starts the next statement where a statement can end there, a `.` or `?.` there is `Expected expression`, and without `--compat-asi` a declaration that ends there lacks its `;`, as in `const z = x++` followed by `[0];` on the next line. An arrow function ends at a line break in the same way: a `(`, a `[` or a template on the line after a concise body that ends in an update starts the next statement where a statement can end there. With `--compat-asi`, it also starts the next class member, and it does both after a concise body that ends in an asserted type; so does a line that starts with `*`, `/`, `+`, `-`, `in` or `instanceof` after a block body, such as a generator method after a field.
- Comma operator (`,`) for left-to-right sequence expressions.
- Numeric literals: decimal, hex (`0x`), binary (`0b`), octal (`0o`), scientific notation, and numeric separators (`1_000_000`, `0xFF_FF`, `0b1010_0001`, `0o77_77`, `1.5e1_0`).
- Template literals with interpolation and tagged templates (``tag`...```,`String.raw`). Tagged templates support the TC39 Template Literal Revision (ES2018): malformed escape sequences (e.g.,`\u{`,`\xG1`) set the cooked segment to`undefined` while preserving the raw source text; untagged templates still throw `SyntaxError` for invalid escapes.
- Destructuring (array and object patterns with defaults; a destructuring assignment, unlike a declaration, can also target a public or private member, with or without a default).
- Spread operator (`...`).
- `typeof`, `instanceof`, `in`, `delete`.
- Computed property names.
- Shorthand property notation.

### Statements

- `if`/`else if`/`else`
- `switch`/`case`/`default`/`break`
- `try`/`catch`/`finally`
- `throw`
- `return`
- Block statements
- `for...of` and `for await...of` (see [Supported Iteration](#supported-iteration))
- `for...in` via `--compat-for-in-loop` (see [`for...in`](#forin-loop))
- `while` and `do...while` via `--compat-while-loops` (see [`while` and `do...while`](#while-and-dowhile))
- `import`/`export` (ES module system)

### Explicit Resource Management

`using` and `await using` declarations (ECMA-262 draft, ES2027, §14.3.1 [Explicit Resource Management](https://tc39.es/ecma262/#sec-let-and-const-declarations)) are supported in a block, directly in a function body, at a module's top level, and in the head of a `for`, `for...of` or `for await...of` statement. In a `for(init; test; update)` head their initializers take the `in` operator only inside brackets or between a conditional's `?` and `:`, as a `let` declaration's do there ([ES2026 §14.7.4](https://tc39.es/ecma262/#sec-for-statement)), so `for (using x = a in b; ; )` and the same head with `await using` are a `SyntaxError` at the `in`. Resources are disposed in reverse order however control leaves their scope: normally, by `break`, `continue` or `return`, with a throw, or through a generator's `return()` at a `yield` inside it. A module disposes its top-level resources once its body completes, before its evaluation settles. A script or eval rejects top-level `using` declarations with a `SyntaxError` before execution; enclose them in a block or function body. `await using` needs `await`: Script code (a script entry, eval, `ShadowRealm.prototype.evaluate`) refuses it outside async functions, in a block too, so enclose it in an async function, and a class static block refuses it in every goal. Outside functions it makes a detected entry a module ([Entry source type](#modules)).

- `using` — Synchronous disposal. When the enclosing block exits, `[Symbol.dispose]()` is called on the bound value.
- `await using` — Asynchronous disposal. When the enclosing block exits, `[Symbol.asyncDispose]()` is called and its result awaited, or `[Symbol.dispose]()` is called when there is no `[Symbol.asyncDispose]`, with the job timing of DisposeResources (§7.5.4): a call that throws is not awaited, and null or undefined resources await once in all.
- `DisposableStack` and `AsyncDisposableStack` are available as built-in constructors.
- `Symbol.dispose` and `Symbol.asyncDispose` are well-known symbols.
- `SuppressedError` is thrown when both the block body and a disposer throw.

```javascript
{
  using file = openFile("data.txt");
  // file is automatically disposed when this block exits
}

const fn = async () => {
  {
    await using conn = openConnection();
    // conn is asynchronously disposed when this block exits
  }
};
```

### Modules

ES module syntax with default, named, and namespace imports/exports. Project code convention prefers named exports for internal modules, but default imports and exports are language-supported. Supported source file extensions: `.js`, `.jsx`, `.ts`, `.tsx`, `.mjs`, `.mts`. Structured-data imports are also supported for `.json`, `.json5`, `.jsonc`, `.jsonl`, `.toml`, `.yaml`, `.yml`, `.csv`, and `.tsv`, and text-asset imports are supported for `.txt` and `.md`. Module paths are resolved relative to the importing file. File extensions can be omitted — the resolver tries source, structured-data, and text-asset extensions in order. Directory imports resolve to `index` files. A module is evaluated once: an import that resolves to a module-source entry file, directly or through an import cycle, gets the entry's own module record, which is already evaluating. A script-source entry is not a module, so an import of its own file loads that file as a separate module, which evaluates once on its own. The CLI tools support WHATWG-style import maps through `--import-map=<file.json>`, `--alias key=value`, and implicit `goccia.json` discovery. Bare specifiers such as `import "zod"` resolve against `node_modules` only when the `import` capability grants it (`--allow-import=node_modules`); see [Module Resolution](module-resolution.md) for the resolution order, the supported `exports` subset, and the deviations from Node.

**Entry source type.** An imported module is always module source; an imported `.cjs` file is refused as CommonJS instead ([Module Resolution](module-resolution.md#commonjs-is-refused-not-parsed)). A `.cjs` entry is always script source, whatever `--source-type` or a configuration names, and an import or export declaration in it is a `SyntaxError` (`A .cjs file is always a Script, and an export declaration belongs to a module`), as Node.js rejects ES module syntax in a CommonJS file; a dynamic `import()` still works there, and top-level `await` is a `SyntaxError` ([ADR 0212](adr/0212-a-cjs-entry-is-always-a-script.md)). For any other entry, an explicit `--source-type=script|module` or `"source-type"` configuration selects the goal. Without one, or with `detect`, `.mjs` and `.mts` select Module, and other entries, including `.js`, `.jsx`, `.ts`, `.tsx` and stdin, use automatic detection: a top-level `import` or `export` declaration, a valid top-level await expression, or, outside functions, a `for await` statement, an `await using` declaration or a `for (await using … of …)` head selects Module ([ADR 0230](adr/0230-detection-reads-a-top-level-await-using-as-module-syntax.md)); `using` without `await` does not. Ambiguous top-level `await` syntax tries the Module reading first and falls back to Script when Script-only syntax prevents that reading. For example, `const await = { 0: "x" }; await[0];` and `let await = 10; await / 2;` (or `await / 2 / 5;`) become Script, while bare `await[0];` and `await /x/.test("x");` stay Module awaits. If both readings fail, the Module error is reported. Under `--compat-annex-b` detection reads HTML-like comments, which only Script code has: an entry that read one and settles on Module is parsed again as a Module without them, and one whose Script reading fails after reading one is read as a Module, which it runs as when that reading parses and has module syntax ([Annex B](#annex-b-web-browser-legacy-features)). Explicit goals do not fall back; [ADR 0140](adr/0140-an-entry-with-module-syntax-runs-as-a-module.md) records the bounded parsing paths.

An otherwise ordinary entry is Script. A dynamic `import()` or an `import.meta` reference alone does not select Module; `import.meta` in a Script is a `SyntaxError`. A detected Module behaves as an imported module: its top-level `var` and function declarations are not properties of `globalThis`, top-level `this` is `undefined`, `import.meta` is available, and it is strict. Script-only compatibility behaviour (`--compat-non-strict-mode`, mapped `arguments`, Annex B block functions, and the global `var` binding of `--compat-var`) does not apply. Explicit Script retains that behaviour and GocciaScript's acceptance of import/export declarations, which a `.cjs` entry does not have; `await` is an identifier there outside async functions and class static blocks, and in every class field's initializer.

[Node 24's syntax detection](https://nodejs.org/docs/latest-v24.x/api/packages.html#syntax-detection) is the precedent for trying another goal, with the order reversed: Node tries Script first. Node additionally treats `import.meta` and lexical redeclarations of CommonJS wrapper names (`require`, `module`, `exports`, `__filename` or `__dirname`) as Module indicators.

Hosts can supply ordinary ES modules through virtual-module configuration. See
[Virtual Module Configuration](virtual-modules.md) for the complete reference.

```javascript
// Named imports (with or without extension)
import { add, multiply } from "./math.js";
import { add, multiply } from "./math";      // resolves to ./math.js, .jsx, .ts, .tsx, .mjs, or .mts
import { "foo-bar" as fooBar } from "./config.json";
// Default imports
import add from "./math.js";
import addAgain, { multiply } from "./math.js";
import addModule, * as mathNamespace from "./math.js";
// Namespace imports
import * as math from "./math.js";
import * as configJson from "./config.json";
import * as configJson5 from "./config.json5";
import * as configToml from "./config.toml";
import * as configYaml from "./config.yaml";
// Named exports
export { myFunction, myValue };
export { localValue as "0" };
// Default exports
export default 42;
export default (a, b) => a + b;
export default class {}
// Inline exports
export const PI = 3.14159;
export let count = 0;
// Re-exports
export { add, multiply } from "./math.js";
export { greet as sayHello } from "./utils.js";
export { "foo-bar" as configValue } from "./config.json";
// JSON imports — top-level keys become named exports
import { name, version } from "./package.json";
import { host as dbHost } from "./config.json";
import { "foo-bar" as featureFlag } from "./feature-flags.json";
// JSON5 imports — top-level keys become named exports
import { name, version } from "./package.json5";
import { host as dbHost } from "./config.json5";
// TOML imports — top-level keys become named exports
import { name, version } from "./package.toml";
import { host as dbHost } from "./config.toml";
// JSONL imports — each non-empty line becomes a string-indexed named export
import { "0" as firstRecord, "1" as secondRecord } from "./events.jsonl";
// YAML imports — top-level keys become named exports
import { name, version } from "./package.yaml";
import { host as dbHost } from "./config.yml";
import { "0" as firstDoc } from "./multi-doc-index.yaml";
// CSV / TSV imports — data rows become string-indexed named exports (headers on by default)
import { "0" as firstRow, "1" as secondRow } from "./data.csv";
import { "0" as firstRow } from "./data.tsv";
// Goccia runtime modules — named exports only, no default export
import * as CSV from "goccia:csv";
import { parse as parseTOML } from "goccia:toml";
// Text asset imports — content plus frozen metadata
import { content, metadata } from "./notes.txt";
import { content as readme, metadata as readmeInfo } from "./README.md";
// Bytes imports — raw file bytes as an immutable-backed Uint8Array (default-only)
import photo from "./photo.png" with { type: "bytes" };
```

Named exports are a project convention for new internal modules because they keep call sites explicit and make refactors easier to review. They are not a language restriction; default exports and imports are supported when a module intentionally exposes a primary value or interoperates with code that uses default exports.

TOML module imports follow the same top-level-object export model as JSON modules. `.toml` files are parsed as TOML 1.1.0 and exposed as named exports from the root table. Arrays of tables stay arrays, nested tables stay objects, and TOML date/time values currently surface as validated strings rather than Temporal values.

JSON5 module imports follow the same top-level-object export model as JSON modules. `.json5` files are parsed with the permissive JSON5 surface, so comments, trailing commas, single-quoted strings, unquoted identifier keys, hexadecimal numbers, signed numbers, and `Infinity` / `NaN` all work during import while still exposing the parsed root object as named exports.

Single-document YAML module imports follow the same top-level-object export model as JSON modules. Multi-document YAML streams are also supported for `.yaml` and `.yml` imports: each document is exposed as a named export under its zero-based string index (`"0"`, `"1"`, ...). If you want an array of documents inside normal runtime code instead of module exports, use the `parseDocuments` named export from `goccia:yaml`. Block scalars, multiline plain and quoted scalar folding, multiline flow collections, YAML 1.2 numeric scalar resolution, YAML double-quoted escapes, self-referential alias graphs, stricter flow collection validation, empty implicit keys, anchored mapping keys, `%YAML` / `%TAG` directives, standard tags, tagged-value metadata (`.tagName`, `.value`), and explicit keys including omitted explicit values are supported.

JSONL (`.jsonl`), CSV (`.csv`), and TSV (`.tsv`) imports expose each record/row as a named export under its zero-based string index (`"0"`, `"1"`, ...). JSONL parses each non-empty line as strict JSON (blank lines are ignored; invalid JSON fails with a line-number error). CSV uses RFC 4180 semantics (comma-delimited, double-quote escaping); TSV uses IANA `text/tab-separated-values` semantics (tab-delimited, backslash escaping) — both default to headers mode. In runtime code, use `goccia:jsonl`, `goccia:csv`, and `goccia:tsv`; those modules expose `parse(...)` / `parseChunk(...)` named exports, and CSV/TSV also support `stringify(...)`, reviver callbacks, and replacer callbacks. They have no default export. See [Data Format Built-ins](built-ins-data-formats.md) for the full API.

Text asset imports (`.txt`, `.md`) expose two named exports: `content` (UTF-8 text with newlines canonicalized to LF) and `metadata` (a frozen object with `kind`, `path`, `fileName`, `extension`, and `byteLength`). The `default` export is the same string as `content`.

Bytes imports (the TC39 [Import Bytes](https://github.com/tc39/proposal-import-bytes) proposal, requested with `with { type: "bytes" }`) load the resolved file as raw bytes and expose a single default export that is a `Uint8Array` backed by an immutable `ArrayBuffer`. Unlike text imports, bytes are preserved exactly — no UTF-8 decoding and no newline normalization, so NUL bytes, non-UTF-8 sequences, and original CRLF/LF newlines are kept verbatim. The attribute selects the loader regardless of the file extension or MIME, matching the proposal's local-host guidance. Because the synthetic module declares only a default export, named imports are rejected; source-phase imports (`import.source`) of bytes modules are rejected as well, while static, dynamic (`import(...)`), and deferred (`import.defer`) forms are all supported and share the module cache by specifier and `type: "bytes"`.

Non-scalar YAML keys are canonicalized into stable JSON-like strings, within [a bound on their text](built-ins-data-formats.md#yaml-gocciayaml). Keys that are not valid identifiers can be imported with string-literal names such as `import { "foo-bar" as fooBar } from "./config.yaml";`. Namespace imports (`import * as ns from "./module.js"`) are supported for script, structured-data, and text-asset modules and produce a non-extensible, null-prototype module namespace object whose exports cannot be assigned or deleted.

Directory/index resolution:

```javascript
import { setup } from "./utils";  // resolves to ./utils/index.js (or .ts, .jsx, etc.)
```

Side-effect imports (`import "module";`) are supported and evaluate the dependency for its side effects. Wildcard re-exports (`export * from "module";`) are supported and forward named exports from the dependency; as in ECMAScript, they do not forward the dependency's default export.

`import.meta` (ES2026 §13.3.12) is supported in module source and provides per-module metadata. The [entry source type policy](#modules) determines whether an entry is Module source; in a script-source entry, `import.meta` is a `SyntaxError`. The `import.meta` object has a null prototype and is identity-stable — the same object is returned on every access within the same module. Two host-defined properties are available:

- **`import.meta.url`** — the current module's canonical address. Filesystem modules use a `file://` URL for the file's real path, with symlinks resolved (e.g., `file:///Users/me/project/src/main.js`); virtual modules preserve configured addresses such as `host:config`, a bare name such as `config` included, and one named by a file path has that path's `file://` URL.
- **`import.meta.resolve(specifier)`** — a synchronous function that resolves a module specifier relative to the current module through the ordinary module loader, aliases and import maps included. Filesystem targets return `file://` URLs, while a virtual target returns the address that is its `import.meta.url`. Throws `TypeError` if called without arguments.

```javascript
// Access the current module's URL
const currentUrl = import.meta.url;

// Resolve a sibling module's path
const helperUrl = import.meta.resolve("./helpers/math.js");
```

`new.target` (ES2026 §13.3.12) is supported inside class constructors. It evaluates to the constructor that was directly invoked with `new`, or the `newTarget` argument supplied to `Reflect.construct`. Outside a constructor, `new.target` is `undefined`.

Dynamic `import()` (ES2026 §13.3.10) is supported. It accepts an arbitrary expression as the module specifier. A computed (non-literal) specifier is a host read outside the module graph, so it needs a `read` grant (`--allow-read`) even for a file inside the project; a string-literal specifier does not (see [Permissions](permissions.md#the-module-graph-exemption)). It loads the module synchronously and returns a Promise that resolves with the module namespace object. On failure, the returned Promise is rejected with the error. Dynamic imports work anywhere expressions are valid — including inside functions, conditionals, and async callbacks.

The parser accepts import attributes syntax (`import(specifier, options)`) and trailing commas. The options expression is evaluated for side effects; enumerable import attribute keys other than `type` are rejected, and `type: "json"`, `type: "text"`, and `type: "bytes"` route dynamic and static imports through the corresponding JSON, text, or bytes module loaders (bytes modules expose a default-only immutable-backed `Uint8Array`). Proposal-phase `import.source(specifier)` follows TC39 Source Phase Imports syntax, but ordinary JavaScript module source objects are still part of the separate ESM Phase Imports proposal. By default, JavaScript source-phase requests resolve normally and then reject with `SyntaxError` because the host has no default source representation for source-text modules. With `--experimental-js-module-source` (or `"experimental-js-module-source": true` / `cfExperimentalJSModuleSource`), JavaScript requests produce cached `ModuleSource` objects without linking, instantiating, or evaluating the module body. Their `constructor` is the realm's `ModuleSource` function, which is not a global and throws a `TypeError` when called or constructed; its `prototype` inherits from that of `AbstractModuleSource`, which is not a global either. Source-phase requests for JSON, text, and other non-JavaScript module kinds currently fail after normal resolution because those module kinds do not expose source objects. Proposal-phase `import.defer(specifier)` resolves with a namespace object that evaluates the module when its exports are observed, while async transitive dependencies with top-level `await` are still evaluated eagerly as part of module linking.

```javascript
// Dynamic import with a computed specifier (needs --allow-read=./helpers)
const moduleName = "./helpers/math.js";
const mod = await import(moduleName);
console.log(mod.add(2, 3)); // 5

// Dynamic import with .then()
import("./config.json").then((config) => {
  console.log(config.name);
});

// Import attributes route to the matching module kind.
const json = await import("./config.json", { with: { type: "json" } });

// Proposal-phase call forms.
const sourcePromise = import.source("./helpers/math.js"); // Promise rejects by default
// With --experimental-js-module-source:
// const sourcePromise = import.source("./helpers/math.js"); // Promise<ModuleSource>
const deferredPromise = import.defer("./helpers/math.js");
```

### Data Structures

- Objects (literal syntax, computed properties, shorthand methods).
- Arrays (literals, sparse arrays, prototype methods).
- Strings (template literals, prototype methods).

### String Escape Sequences

Standard escape sequences in string literals and template literals:

- `\n`, `\r`, `\t`, `\\`, `\'`, `\"`, `\0`
- `\xHH` — Hex byte escape (e.g., `"\x41"` → `"A"`)
- `\uXXXX` — 4-digit Unicode escape (e.g., `"\u0041"` → `"A"`)
- `\u{XXXXX}` — Variable-length Unicode escape (e.g., `"\u{1F4A9}"` → `"💩"`)

### Supported Iteration

GocciaScript supports iteration via `for...of` and `for await...of`, which work with the iterator protocol.

#### Generators

Generator methods are supported as normal method shorthand:

```javascript
const source = {
  *values() {
    yield 1;
    yield* [2, 3];
  },
};
```

In an async generator, `yield*` suspends while awaiting each delegate result. It resumes from a promise reaction without running queued jobs inside the caller's `next()`, `throw()` or `return()` call; a delegate may settle its result after that call returns.

Class generator methods use the same syntax:

```javascript
class Source {
  *values() {
    yield 1;
  }
}
```

The `function*` and `async function*` forms are compatibility syntax and require `--compat-function`, the same flag used for the `function` keyword. Async generator methods (`async *values() { ... }`) are supported by default and return async iterators whose `next()`, `return()`, and `throw()` methods return Promises.

#### `for...of`

Iterates over sync iterables using `[Symbol.iterator]`:

- **Arrays** — Yields each element.
- **Strings** — Yields each character.
- **Sets** — Yields each value.
- **Maps** — Yields `[key, value]` pairs.
- **Custom iterables** — Any object with a `[Symbol.iterator]()` method that returns an iterator.

```javascript
for (const x of [1, 2, 3]) { console.log(x); }
for (const c of "hello") { console.log(c); }
for (const [k, v] of new Map([["a", 1]])) { console.log(k, v); }
```

**Destructuring in bindings:** The loop variable can use destructuring patterns:

```javascript
for (const [a, b] of [[1, 2], [3, 4]]) { console.log(a + b); }
```

**`break`:** Exits the loop early. Supported inside `for...of`.

#### `for await...of`

Iterates over async iterables using `[Symbol.asyncIterator]`. Works inside `async` functions and at the top level of a module (with top-level `await`); outside functions, a `for await` or `for (await using ...)` makes a detected entry a module ([Entry source type](#modules)). At the top level of Script source, such as an entry run with `--source-type=script` or the REPL, `for await` and `for (await using ...)` are a `SyntaxError` (ES2026 §14.7.5; the ES2027 draft for `await using`), since a Script has no top-level `await`, and so are both, in any source, in a function that is not `async`:

```javascript
// Inside an async function
const fn = async () => {
  for await (const x of asyncIterable) {
    console.log(x);
  }
};

// At the top level (ES2022+)
for await (const x of asyncIterable) {
  console.log(x);
}
```

Each value is awaited before the loop body runs. Works with sync iterables too — Promises yielded by a sync iterator are awaited.

### JSX

**Enabled by default.** JSX is handled by a source-to-source pre-pass transformer that converts JSX syntax into `createElement` function calls before the main compilation pipeline. This keeps the core lexer, parser and compiler untouched.

Users must provide their own `createElement` (and `Fragment` for `<>...</>`) in scope:

```javascript
const createElement = (tag, props, ...children) => ({ tag, props, children });
const Fragment = Symbol("Fragment");

const el = <div className="active">Hello {name}</div>;
// Transformed to: createElement("div", { className: "active" }, "Hello ", name)
```

**Supported syntax:** Elements, self-closing tags (`<br />`), fragments (`<>...</>`), string/expression/boolean attributes, spread attributes (`{...props}`), shorthand props (`<div {value} />` → `value={value}`), expression children (`{expr}`), nested JSX in expressions, member tag names (`<Foo.Bar />`), tag names with a dash (`<my-element />`) or a namespace (`<svg:rect />`), and TypeScript type arguments on an opening or self-closing tag (`<Select<string> value="a" />`), which are erased (see [Angle Brackets and JSX](type-annotations.md#angle-brackets-and-jsx)). Attribute strings and JSX text decode decimal (`&#65;`) and lowercase-`x` hexadecimal (`&#x42;`) character references up to U+10FFFF and HTML 4.01's named ones plus `&apos;` (JSX text is decoded after its whitespace is trimmed); anything else after `&` (an unknown or HTML5-only name, a missing `;`, `&#X41;`, a value past U+10FFFF) stays as written. Namespaced attribute names (`xlink:href`) and non-ASCII attribute names are **not** supported; both are reported as an unsupported-attribute-syntax `SyntaxError`. Whitespace and comments may stand between attributes, around `=`, inside a spread's or shorthand's braces and inside a closing tag. Where whitespace or a comment after `<` opens an element is set out in [Angle Brackets and JSX](type-annotations.md#angle-brackets-and-jsx).

The braces of an attribute's value, a spread attribute, a child and a spread child each hold one expression, as in the JSX grammar, and the factory's call takes it as one argument or one property. A comma expression is one, as TypeScript reads it, and goes into the call in parentheses: `<p>{a, b}</p>` passes `b`. Anything else is a `SyntaxError` at the first token that does not belong, naming the braces it is in (`<p a={1, b: 2} />` is `JSX: Expected "}" to end the value of attribute a, found ":"`), so no text in braces runs outside the call it is copied into. The text is read as it would be in each kind of function it may stand in, since `await` and `yield` are operators in some and names in others. Where reading either word as a name gives other tokens than reading it as an operator, as a `/` after it does, which divides after a name and starts a regular expression after an operator, the text is a `SyntaxError` at the first such token (`{await /a/.test(s)}`); parentheses around what each applies to settle it (`{(await) / 2}`, `{await (/a/)}`). An HTML-like comment (`<!--`, or `-->` at the start of a line), which `--compat-annex-b` would read past the `}`, is a `SyntaxError` too. The text is read under the program's own options, so a function in braces may leave out its semicolons only under `--compat-asi`. An attribute's value or a spread with no expression (`a={}`, `{...}`) is a `SyntaxError` too; a child's braces with nothing or only comments in them are left out.

A tag name is passed as TypeScript passes it, and as Babel does with `throwIfNamespace: false` (by default Babel refuses a namespaced tag). A plain name that starts with a lowercase ASCII letter (`"div"`), a name with a `-` in it, whatever its case (`<my-element />`, `<A-B />`), and a namespaced name (`<svg:rect />`) are strings. `this`, a member name, whatever its case (`<Foo.Bar />`, `<ui.button />`, `<this.x />`), and every other name (`<Button />`, `<$x />`, `<_x />`, a name whose first letter is not ASCII) are the value they spell. A member name holds no `-`, so `<a.b-c />` and `<a-b.c />` are a `SyntaxError`: the JSX grammar lets each part hold one, and Babel's parser reads `<a.b-c />` with the property `b-c`, but no value has such a name, and TypeScript writes `<a-b.c />` as the subtraction `a-b.c`. A member of a namespaced name (`<a:b.c />`) and an escape sequence anywhere in a tag name (`<\u0061 />`, `<ui.\u0062 />`) are a `SyntaxError` too, as in TypeScript. On the line after an expression's end, where a `<` may compare, only a name without a `-`, or such names joined by dots with nothing between them, is read as a tag name. Whitespace and comments may stand around a tag name's `.` or `:`, in a closing tag too (`</ ui . button >`), and a closing tag that names another element is a `SyntaxError` that names both.

**Custom factory:** The factory and fragment function names can be overridden per-file using pragma comments (`@jsxFactory`, `@jsxFragment`) at the top of the file, before any code. A value must be a name or names joined by dots (`h`, `Preact.h`); any other value is ignored, as TypeScript and esbuild ignore such a value in their `@jsx` pragma, and the default name stays. A value written with an escape (`\u0068`) is ignored too.

The transformer generates an internal source map, which gives a `SyntaxError` its place in your file. JSX is enabled for every source a restricted profile's front end parses (`HostPipelineOptions` in `Goccia.Eval` sets `ppJSX`); `TGocciaEngine` has no switch to turn it off short of `Profile.Restricted` False, whose whole-language profile reads no JSX ([ADR 0306](adr/0306-unrestricted-profile-reads-an-entry-as-the-whole-language.md)); `goccia:ast`'s `jsx` option still reads it in either. Opening-tag detection reads the tokens around a `<`, not the statements, so source that merely looks like JSX where the transformer does not see a type (see [Angle Brackets and JSX](type-annotations.md#angle-brackets-and-jsx)) can start a JSX scan; when that scan stalls on a character no branch consumes, exceeds the nesting bound, or reaches the end of input inside an opening tag, the transformer reports a `SyntaxError` positioned in the original source rather than scanning on. An element or fragment whose children reach the end of the input is a `SyntaxError` at its `<` (`JSX: Element <div> has no closing tag </div>`), and so is a closing tag that the input ends inside; TypeScript rejects the same cases. A missing closing tag never turns the rest of the file into text.

**Extensions:** the transformer runs for `.js`, `.jsx`, `.tsx`, and `.mjs`. It never runs for `.ts` or `.mts`, where a leading `<` is type syntax rather than a tag — see [Angle Brackets and JSX](type-annotations.md#angle-brackets-and-jsx). `.js` and `.mjs` sources containing JSX are still transformed, and report a "JSX syntax found in source with a non-JSX extension" warning.

#### Source maps

With `--source-map`, [`GocciaRunner`](build-system.md#execution-mode) and [`GocciaBundler`](build-system.md#gocciabundler-bundler) write a map from the code the JSX transform makes back to your file, for other tools to read (Source Map version 3). A file without JSX gets no map, because nothing else moves its lines.

Runtime errors, stack frames, and profiler positions in a file with JSX are translated back to the file's own line and column when the file is compiled, including in compiled bytecode files. A coverage report of such a file names its own lines and columns too ([Testing](testing.md#jsx-source-map-integration)).

### Regular Expressions

**Supported.** GocciaScript implements:

- `RegExp(pattern, flags?)` and `new RegExp(pattern, flags?)`
- Regex literals: `/pattern/flags`
- Flags: `d`, `g`, `i`, `m`, `s`, `u`, `v`, `y`
- RegExp instance properties: `source`, canonicalized `flags`, `lastIndex`, `global`, `ignoreCase`, `multiline`, `dotAll`, `unicode`, `sticky`, `unicodeSets`, `hasIndices`
- Match indices through the `d` flag, exposed as UTF-16 code unit `[start, end]` pairs on `match.indices` and `match.indices.groups`
- `RegExp.escape()` (ES2025)
- Named capture group names are validated as identifier-name code points. Duplicate named capture groups may appear in different alternatives of a disjunction (`|`), e.g., `/(?<year>\d{4})-\d{2}|\d{2}-(?<year>\d{4})/`. The `groups` property returns the value from whichever alternative participated, and `\k<name>` backreferences resolve to the correct group within each alternative.
- `RegExp.prototype.exec()`, `test()`, `toString()`, and the `Symbol.match`, `Symbol.matchAll`, `Symbol.replace`, `Symbol.search`, and `Symbol.split` hooks
- String integrations for `replace`, `replaceAll`, `split`, `match`, `matchAll`, and `search`, including custom protocol objects with the corresponding well-known symbol methods

`RegExp(existingRegExp)` without `new` and without an explicit flags argument returns the original regex object. `new RegExp(existingRegExp)` still creates a clone.

Regex literals are lexed context-sensitively: a `/` starts a regular expression where an operand is expected and divides after a complete operand. The parser also scans ahead of itself, to tell an arrow function's parameters, a destructuring pattern, a template substitution, a conditional's branches from other code, and whether a `for` header that cannot be read has a `;` of its own, which says which error it is ([ADR 0365](adr/0365-a-for-head-is-read-once-by-the-parse.md)); a header that can be read is read by the parse itself, each token once except the first ones of a `using` or `await using` declaration ([which loop a head is](#which-loop-a-head-is)). Every such scan reads a `/` by one rule, the one the parse follows ([ADR 0401](adr/0401-a-scan-ahead-reads-a-slash-as-the-parse-does.md)). The one that tells an arrow function's parameters, the one over an expression in a type and the one that steps over a type alias, an interface or a `declare` declaration first read type arguments and asserted types as the parser does, inside brackets, patterns and templates too, so a `/` after `new Box<number>` or `x as Array<number>` divides ([ADR 0375](adr/0375-groups-in-arrow-parameters-and-in-types-are-read-as-the-parse-reads-them.md), [ADR 0376](adr/0376-erased-declarations-are-stepped-over-by-the-scan-that-reads-groups.md)). A `/` divides only right after an operand ends: a name (`await` and `yield` used as names, and a variable named `of`, included), `this`, a literal, a template literal, a property or private name, the `)` of a grouped expression or call, the `]` of an array literal or index, the `}` of an object literal, of a `match` expression or of a function or class expression's body, a type an assertion or a return type ends with, a non-null `!`, or a postfix `++` or `--` on its line. Everywhere else it starts a regular expression: after an operator, an opening `(`, `[` or `{`, a keyword such as `return`, `typeof` or `case`, the `)` of a statement's head (`if`, `while`, `for`, `with`), the `}` of a block or of a declared function's, class's or interface's body, `await` where it is the operator (in an async function or arrow, or in module code), `yield` in a generator, and the `of` of a `for...of` head. After a declaration's binding or its type, `debugger` and the label of `break` or `continue` it starts one too, as the parse asks for the token after them by name ([ADR 0332](adr/0332-a-token-asked-for-by-name-is-read-as-an-operator-first.md)). To tell these apart a scan follows each function, method, class, interface and `match` head to its body, tells an expression from a declaration by whether an operand is still to come, and reads `await` and `yield` with the kind of function around them, as the parse sets it in each function's, method's and arrow function's body: async after `async`, a generator after `*`. In a type, as in TypeScript, and in a type alias, an interface or a `declare` declaration, both are names until a function there makes them operators again ([ADR 0412](adr/0412-the-scan-of-an-expression-in-a-type-only-finds-where-it-ends.md)). A `{` after an operator, `as`, `satisfies`, `extends` or `new` opens an object literal, except where it opens a body. A `!` on the same line after the end of an operand is read as a non-null assertion in every file, so a `/` after it divides; elsewhere `!` is logical and a `/` after it starts a regular expression. A `!` straight after a postfix `++` or `--` is a `SyntaxError`, as in TypeScript; `(n++)! / 2` divides.

Current gaps from full ECMAScript RegExp semantics:

- The `u` flag enables Unicode-aware matching with property escapes (`\p{Letter}`) and code point escapes (`\u{1F600}`), but does not yet cover the full ECMAScript Unicode specification.
- The `v` flag (Unicode sets) supports set notation: nested classes, intersection (`&&`), subtraction (`--`), string literals (`\q{…}`), and properties of strings such as `\p{RGI_Emoji}`.
- Groups, lookarounds and nested `v`-flag classes may nest 1,023 levels deep (1,024 with the pattern itself); a deeper pattern is a `SyntaxError` (`Invalid regular expression: nesting exceeds the supported limit of 1024 levels`), and on the WebAssembly build past 256. See [Nesting Depth](#nesting-depth).
- A match attempt stops with an `Error` at either of two engine limits: 100 steps per subject code unit, at least 10,000,000 (`Maximum regular expression step count exceeded`), or 10,000,000 backtrack entries (`Maximum regular expression backtrack stack size exceeded`). A greedy loop over one character, class or dot (`a*`, `.*`, `[a-z]+`) keeps one entry for its whole run; loops over wider bodies such as `(?:ab)*`, and any loop inside a lookbehind, keep one per iteration. See [ADR 0128](adr/0128-regexp-vm-resource-limits.md).

## TC39 Proposal Details

GocciaScript implements several active TC39 proposals alongside core ECMAScript support.

### Decorators (Stage 2.7)

TC39 Stage 2.7 decorators ([proposal-decorators](https://github.com/tc39/proposal-decorators)) and decorator metadata ([proposal-decorator-metadata](https://github.com/tc39/proposal-decorator-metadata)) are fully supported.

**Supported decorator targets:**

- Class declarations (`@decorator class C {}`)
- Exported class declarations, with the decorators before or after `export` or `export default` (`export @decorator class C {}`, `@decorator export class C {}`, `export default @decorator class {}`, `@decorator export default class {}`). Decorators may not appear on both sides of `export` in one declaration, and decorators before `export` must decorate a class: both are a `SyntaxError` ([tc39/ecma262#2417](https://github.com/tc39/ecma262/pull/2417), Exports, Static Semantics: Early Errors)
- Instance and static methods (`@decorator method() {}`)
- Getters and setters (`@decorator get x() {}`, `@decorator set x(v) {}`)
- Class fields (`@decorator field = value;`)
- Auto-accessors (`@decorator accessor prop = value;`)
- Private elements (`@decorator #method() {}`)

**Decorator context object properties:** `kind`, `name` (a public member's property key, a string or a symbol; a private member's `#name` as a string; a class's name, or the binding's name or property key an anonymous class takes its name from), `access` (with `get`/`set`; a private method's has `get` and `has`, which check the class's brand and return the decorated method), `static`, `private`, `addInitializer`, `metadata`.

**Decorator expressions:** A decorator is a name (`@log`), names and private names joined by `.` (`@decorators.log`, `@Registry.#log`), one call of that (`@factory(arg)`, `@decorators.factory(arg)`), or an expression in parentheses (`@(expr)`) ([tc39/ecma262#2417](https://github.com/tc39/ecma262/pull/2417), Decorators). Anything else is a `SyntaxError` at the token that cannot stand there, before the file runs: a literal or a keyword after the `@` (`@1`, `@new d()`, `@this`), and a token that goes on past the end of a decorator, such as `.`, `?.`, `(`, a template or a `[` outside a class body (`@d()()`, `@d().e`, `@(d)()`, `@d?.e`, ``@d`x` ``, `@d[0] class C {}`). In a class body a `[` after a decorator starts the member's computed name: `@d [key]() {}`. Put any other expression in parentheses: `@(d()())`. In a TypeScript file a decorator's call may take type arguments, which are erased: `@factory<string>(arg)`, as in TypeScript. A decorator that is no call takes none, so `@log<string> class C {}` is a `SyntaxError`.

**Auto-accessors:** The `accessor` keyword creates a property backed by a private storage slot with generated getter/setter methods:

```javascript
class C {
  accessor name = "default";
}
// Equivalent to a private #name field with get name() / set name(v)
```

The storage is a private name of its own, so it is not an own property, and the getter and setter throw `TypeError` on an object without it. Instance auto-accessors are initialized together with fields, in source order; a `static accessor` is initialized once, on the class, in order with static fields and blocks. Following the proposal text in [tc39/ecma262#2417](https://github.com/tc39/ecma262/pull/2417), the generated `name` property is enumerable, unlike a class getter or setter.

**`addInitializer`:** Decorators can register initialization callbacks via `context.addInitializer()`. Timing depends on decorator kind:

- Class decorators: after the class is fully defined and static fields are assigned.
- Static method/getter/setter: during class definition, after static methods are placed.
- Non-static method/getter/setter: during class construction, before field initialization.
- Field/accessor: during construction, immediately after the decorated element is initialized.

`addInitializer` throws a `TypeError` when its argument is not callable, and when it is called after its decorator has returned, for example through a context the decorator kept. Each decorator gets its own context, so a later decorator cannot add initializers through an earlier one's `addInitializer` either.

**`Symbol.metadata`:** Each decorated class receives a `[Symbol.metadata]` property containing a null-prototype object. Metadata objects inherit from the parent class's metadata via prototype chain.

```javascript
const meta = (value, context) => {
  context.metadata.decorated = true;
};

@meta
class C {}

C[Symbol.metadata].decorated; // true
```

**Writing wrappers:** Wrapping decorators need call-site `this` to flow through. Arrow functions capture lexical `this`, so they are not suitable. The `function` keyword is not available by default. Use **object-method shorthand** — it produces a real function with call-site `this` binding:

```javascript
const wrap = (method, context) => ({
  [context.name](...args) {
    return method.apply(this, args); // this = call-site receiver
  },
})[context.name];
```

The computed key `[context.name]` preserves the wrapper's `.name` for stack traces.

**Not supported:** Parameter decorators.

### Decorator Metadata (Stage 2.7)

Decorator metadata works as described in [Decorators](#decorators-stage-27) — each decorated class receives a `Symbol.metadata` property with prototype-chain inheritance. See [proposal-decorator-metadata](https://github.com/tc39/proposal-decorator-metadata).

### Type Annotations (Stage 1)

Supported — the [TC39 Type Annotations](https://tc39.es/proposal-type-annotations/) proposal's types-as-comments semantics by default, with the optional `--strict-types` runtime extension adding runtime enforcement.
See [Type Annotations](type-annotations.md) for the supported syntax, the extension-driven `<` disambiguation, and the unsupported forms. TypeScript's `namespace` declarations are not types: they run as the code `tsc` emits for them ([Namespaces](type-annotations.md#namespaces)).

### Pattern Matching (Stage 1)

GocciaScript supports the Stage 1 [TC39 Pattern Matching](https://tc39.es/proposal-pattern-matching/) draft.

```javascript
const result = match (message) {
  { type: "ok", value: const value }: value;
  { type: "error", reason: const reason }: `failed: ${reason}`;
  default: "unknown";
};
if (point is { x: const x, y: const y } and { kind: "cartesian" }) {
  x + y;
}
```

`is` sits on the line of the value it tests, and a pattern's `as` and postfix `if (...)` guard sit on the line of the pattern they follow; see [Automatic Semicolon Insertion](#automatic-semicolon-insertion) for a line that starts with any of them.

Supported pattern forms include wildcard (`_`), value patterns, `let`/`const` bindings, object and array/list patterns, rest wildcards, relational patterns (`<`, `<=`, `>`, `>=`), guard patterns (`if (...)`, standalone or combined with `and`, `or`, or `not`, as well as the same-line postfix `Pattern if (...)` form), `as`, `and`, `or`, `not`, and `Symbol.customMatcher` value patterns.

Bindings are transactional: failed matches do not mutate the surrounding scope, and successful bindings are visible only in the matched body or clause expression. `or` alternatives must bind the same names with the same declaration kinds, and `not` patterns cannot contain bindings.

GocciaScript also implements proposal-note integrations:

```javascript
for (const item is { id: const id } of items) {
  id;
}
for await (const item is { id: const id } of asyncItems) {
  id;
}
try {
  work();
} catch (error is { code: const code }) {
  code;
}
```

The filtered `for...of` form currently requires an identifier subject before `is`; destructuring subjects before `is` are rejected. Pattern catches cannot be combined with catch type annotations.

### Enum Declarations (Stage 1)

GocciaScript supports the [TC39 proposal-enum](https://github.com/tc39/proposal-enum) `enum` declaration. Enums create frozen, null-prototype objects with typed member values, unless an initializer added a property or set a prototype through the enum's name (see Semantics).

```javascript
enum Direction {
  Up = 0,
  Down = 1,
  Left = 2,
  Right = 3
}

Direction.Up;           // 0
typeof Direction;       // "object"
[...Direction];         // [["Up", 0], ["Down", 1], ["Left", 2], ["Right", 3]]

// Self-references: members can reference prior members and the enum itself
enum Flags {
  Read = 1,
  Write = 2,
  ReadWrite = Read | Flags.Write
}

// Allowed value types: Number, String, Symbol, BigInt
enum Color { Red = "red", Green = "green" }
enum Tokens { Alpha = Symbol("alpha"), Wide = 2n ** 64n }
enum Level { Low, Medium, High = 10, Highest } // 0, 1, 10, 11
```

**Semantics:**

- A member name is an identifier name or a string literal, as in the proposal: a reserved word (`class`, `default`, `yield`), an escaped one (`cl\u0061ss`) and a string that spells one (`"class"`) each name the member of that name. A number, a computed name (`[key]`), a template literal or a private name (`#a`) is a `SyntaxError`. An enum may not have two members of the same name, as the proposal says: `enum E { A = 1, A = 2 }` is a `SyntaxError` (`Duplicate enum member 'A'`) at the second member, before any of the code it appears in runs. A name is compared as its string value, so `A`, `"A"`, `\u0041` and `"\u0041"` are one name, as are `class` and `"class"`, and `__proto__` written twice is a duplicate like any other name. Names that differ only in case (`a`, `A`), in Unicode normalization form (`"\u00e9"`, `"e\u0301"`) or in their digits (`"1"`, `"01"`) are different names.
- A later initializer can name an earlier member directly only where that name is an identifier reference: `B = A`, but not `B = class`, nor `B = yield` in strict code. A member named with a reserved word is reached through the enum (`B = E.class`). Where such a name is an identifier reference, it reads the member: `await` inside an arrow function in an `async` function or a class static block, for example.
- A string name that spells no identifier name (`"a b"`, `""`, `"1a"`, `"%this"`) binds nothing in later initializers and shadows nothing there, so `this`, `super`, `new.target`, `arguments` and private names keep their meaning; the member is reached through the enum (`E["a b"]`). A string that spells an identifier name (`"x"`, `"\u0078"`) is a binding like `x`.
- A member may leave out its initializer, as in TypeScript: it is `0` when it is the first member, and the previous member's value plus one when that value is a Number (`enum Level { Low, Medium, High = 10, Highest }` is `0`, `1`, `10`, `11`; `enum E { A = 1.5, B }` makes `B` `2.5`). After a member whose value is no Number there is nothing to count from: when its initializer is a literal of another type (a string, a template, a BigInt, a boolean or `null`) the member is a `SyntaxError` before any code runs, and otherwise a `TypeError` when the declaration reaches it (`typeof` must be `"number"`, so a `Number` object does not count). Both say `Enum member 'B' has no initializer, and the member before it, 'A', is not a number`. TypeScript also refuses a member after a number its checker cannot compute (`A = s.length, B`); GocciaScript counts from the value the initializer gives. Auto-initializers go beyond proposal-enum, which leaves them to a future proposal ([ADR 0303](adr/0303-enum-members-without-an-initializer-count-up.md)).
- Member values must be Number, String, Symbol, or BigInt — other types throw `TypeError`. The check runs once every initializer has run, before the enum is finished, so a refused value does not stop the initializers after it.
- A finished enum is non-extensible and has a `null` prototype, unless an initializer set another. Inside an initializer the enum's name is the enum being declared, as in the proposal's desugaring (`let E = Object.create(null)`, then one `Object.defineProperty` per member): it has a `null` prototype from the start (`typeof E.toString` is `"undefined"`), a reference an initializer keeps is the finished enum, and each member is defined on it as its initializer finishes, enumerable, non-writable and non-configurable from then on, so a later initializer's assignment, `delete` or redefinition of it throws a `TypeError`. A property an initializer made under a later member's name is redefined as `Object.defineProperty` with the member's descriptor would redefine it: a configurable one is replaced, a non-configurable one becomes the member when it is an enumerable data property that is still writable or already is that member, and any other throws a `TypeError`. As in the desugaring, the enum stays extensible until the declaration ends: a property an initializer adds through the name (`E.extra = 5`) stays an own property of the finished enum but is no member, is not iterated, and, while it is writable or configurable, leaves the enum not frozen; freezing, sealing or preventing extensions in an initializer makes the define of the next member the enum has no property for throw; a prototype an initializer sets stays. [ADR 0271](adr/0271-an-enum-declaration-defines-its-members-on-the-enum-itself.md) records these choices and where they differ from the desugaring.
- Members are own properties of the enum, non-writable and non-configurable, whatever their names (`__proto__` included); nothing on `Object.prototype` (a setter, a getter, a read-only property, or `Object.prototype` frozen) changes which members a declaration has.
- `Symbol.iterator` yields `[key, value]` entry pairs in declaration order, whatever the names: `enum E { b = 1, "10" = 2, "2" = 3 }` iterates `b`, `10`, `2`. `Object.keys(E)` and the other own-key listings follow the ordinary property order of an object, which lists integer-like names first (`2`, `10`, `b`).
- `Symbol.toStringTag` is set to the enum name.
- `export enum` is supported for module exports.

**Not supported (future directions in proposal):**

- Algebraic Data Type (ADT) enums.
- Enum decorators.
- `enum` expressions.

### Temporal (Stage 4)

Modern date/time API. Temporal is a finished (Stage 4) TC39 proposal that has not yet been merged into a ratified ECMA-262 edition. See [Built-in Objects](built-ins.md) for the full Temporal API reference. See [proposal-temporal](https://tc39.es/proposal-temporal/).

### Math.clamp (Stage 2)

Clamp a value to a range: `Math.clamp(value, min, max)`. See [proposal-math-clamp](https://github.com/tc39/proposal-math-clamp).

### Math.sumPrecise (ES2026)

Precise summation of iterables using exact finite accumulation and final double rounding: `Math.sumPrecise(iterable)`. See [ES2026 §21.3.2.34](https://tc39.es/ecma262/#sec-math.sumprecise).

### Map.prototype.getOrInsert (ES2026)

Get existing value or insert a default/computed value: `map.getOrInsert(key, default)`, `map.getOrInsertComputed(key, callbackFn)`. See [ES2026 §24.1.3](https://tc39.es/ecma262/#sec-map.prototype.getorinsert).

WeakMap also implements the ES2026 upsert methods: `weakMap.getOrInsert(key, default)` and `weakMap.getOrInsertComputed(key, callbackFn)`. WeakMap keys must be objects or non-registered symbols.

### WeakRef and FinalizationRegistry (ES2021)

Weak references and finalization registries are supported for objects and non-registered symbols, matching the existing weak-key domain used by WeakMap and WeakSet. Primitives and `Symbol.for()` registry symbols are rejected because they cannot be held weakly.

`new WeakRef(target)` creates a weak reference. `weakRef.deref()` returns the target while it is still live and returns `undefined` after the target has been collected. Both construction and `deref()` add the target to the current job's kept-objects set, so repeated `deref()` calls in the same job are stable.

`new FinalizationRegistry(cleanupCallback)` creates a registry. `registry.register(target, heldValue, unregisterToken?)` registers a weak target and held value, and `registry.unregister(unregisterToken)` removes matching registrations. Explicit `Goccia.gc()` performs collection and enqueues cleanup jobs; cleanup callbacks run through the runtime's idle checkpoint after the normal microtask queue, not synchronously inside `Goccia.gc()`. Cleanup callback errors are surfaced as uncaught host callback errors.

### Error.isError (ES2026)

Reliable brand check for error objects: `Error.isError(value)`. See [ES2026 §20.5.2.1](https://tc39.es/ecma262/#sec-error.iserror).

## Recommended Profile and Compatibility Paths

### `var` Declarations

**Implemented; disabled by the recommended profile.** Use `let` or `const` by default, or enable `--compat-var` when ECMAScript `var` semantics are required. `var` has function-scoping and hoisting behavior that leads to subtle bugs:

```javascript
// In JavaScript, this prints "undefined" then "5"
// because var is hoisted and function-scoped
console.log(x); // undefined (hoisted)
var x = 5;
console.log(x); // 5
```

With `let`/`const`, accessing before declaration is a `ReferenceError` (Temporal Dead Zone), which catches bugs early.

When disabled (default), `var` declarations are a `SyntaxError`. With `--warning-unsupported-features`, the parser warns and skips the declaration for migration diagnostics, but no `var` binding is created. The declaration is read as `--compat-var` reads it, so in `var f = () => { if (a) {} /}/.test(s); };` the `/` after the block's `}` begins a regular expression. A loop whose head declares with `var` is skipped as a whole with this warning ([warning mode and loop heads](#warning-mode-and-loop-heads)). Use `--compat-var` for real `var` semantics.

When enabled (CLI: `--compat-var`, engine API: the `VarDecl` switch of `Engine.Profile`, config: `{"compat-var": true}`), `var` declarations follow ES2026 §14.3.2 semantics: function-scoped (escapes blocks), hoisted to function top as `undefined`, redeclaration allowed, no TDZ, with destructuring, for-of, and enabled for-in support. Script-level `var` bindings are global-backed: they create or reuse own `globalThis` properties, new properties are writable/enumerable/non-configurable, and declaration-only redeclarations preserve an existing own global property value. See [Architecture § Scope Chain Design](architecture.md#scope-chain-design).

### `function` Keyword

**Implemented; disabled by the recommended profile.** Use arrow functions or shorthand methods by default, or enable `--compat-function` when ordinary function syntax is required.

When disabled (default), `function` declarations and expressions are a `SyntaxError`. With `--warning-unsupported-features`, the parser emits the historical warning and recovers by treating declarations as no-ops and expressions as `undefined`:

```text
Warning: 'function' declarations are not supported by default in GocciaScript
  Suggestion: Use arrow functions: const name = (...) => { ... }; for this binding, use method shorthand: ({ name(...) {} }).name, or enable --compat-function
  --> script.js:1:1
```

In warning mode, function expressions in assignment position evaluate to `undefined`. Generator function declarations (`function*`) are also skipped. A skipped function, like a skipped loop or `with` statement, is read as `--compat-function` reads it before it is dropped ([warning mode and loop heads](#warning-mode-and-loop-heads)), so a statement in its body, a default in its parameter list and a `/` after a block in either are read as in a function that runs. Use `--compat-function` for real function syntax and binding semantics.

GocciaScript provides two function definition styles that cover most use cases without the `function` keyword's legacy pitfalls (`this` binding confusion and hoisting surprises):

- **Arrow functions** (`(x) => x + 1`) — Lexical `this`, no hoisting, no own `arguments`. Use for standalone functions, callbacks, and closures.
- **Shorthand methods** (`method() {}`) — Call-site `this`. Use in object literals and class definitions where `this` binding is needed.

When enabled (CLI: `--compat-function`, engine API: the `FuncDecl` switch of `Engine.Profile`, config: `{"compat-function": true}`), `function` declarations and expressions are supported. Their implicit `arguments` object still requires `--compat-arguments-object`.

- **Function declarations** (`function name(params) { body }`) parse as `TGocciaFunctionDeclaration` nodes whose body is backed by `TGocciaFunctionExpression`, which produces call-site `this` binding (not lexical). Declarations are hoisted: both the name and the function value are available before the declaration is reached, matching ES2026 §15.2.4 (InstantiateOrdinaryFunctionObject) / §10.2.11 (FunctionDeclarationInstantiation) semantics.
- **Sloppy block-level function declarations** follow Annex B web-compatibility semantics only when both `--compat-function` and `--compat-non-strict-mode` are active for script source. In that mode, entering a block or switch case initializes the block lexical binding, and reaching an ordinary `function` declaration updates the var binding of its name. The declaration stays purely block-scoped, with no var binding, when a parameter of the enclosing function has its name or when a `var` in its place would be an early error: a `let`, `const`, `class` or other lexical declaration of the name in the function body, the script, or an enclosing block or loop head, another function declaration of the name in an enclosing block, or a destructured catch parameter (duplicate declarations in one block all keep the var binding, as in SpiderMonkey and V8). A function declaration that is the whole body of an `if` or `else` clause behaves as if it were in a block of its own. `Goccia.Compiler` decides this (`AnnexBWalkList`). Strict code, module source, `async function`, `function*`, and `async function*` keep GocciaScript's block-scoped behavior.
- **Function expressions** (`const f = function(params) { body }`) parse as `TGocciaFunctionExpression` nodes. Named function expressions (`const f = function g(params) { body }`) create a read-only self-binding of the name (`g`) visible only inside the function body for recursion, matching ES2026 §15.2.5 (InstantiateOrdinaryFunctionExpression) semantics.
- **Async functions** (`async function name(params) { body }`) are supported in both declaration and expression forms.
- **Generator functions** (`function*`, `async function*`) are supported when this flag is enabled. Generator method shorthand (`*method()`, `async *method()`) does not require the flag.
- **`prototype` property** — Per ES2026 §10.2.5 MakeConstructor, function declarations and expressions, generator declarations and expressions, and async generator declarations and expressions all carry an own `prototype` data property whose value is a fresh ordinary object. Plain async functions, arrow functions, concise object/class methods, and getter/setter functions do not. The `prototype` descriptor is `{ writable: true, enumerable: false, configurable: false }` for ordinary functions and the same `{ writable: true, enumerable: false, configurable: false }` for generators and async generators (§15.5 / §15.6). For ordinary functions only, the prototype object additionally carries an own `constructor` data property — `{ writable: true, enumerable: false, configurable: true }` — back-referencing the function. Generator and async-generator prototypes do **not** receive an own `constructor`: per §27.5.1.1 / §27.7.1.1, `g.prototype.constructor` is inherited from `%GeneratorFunction.prototype.prototype%` / `%AsyncGeneratorFunction.prototype.prototype%` (resolving to the corresponding non-callable function prototype object), not the specific generator function — so an own back-reference would be incorrect. Generator prototype objects inherit from `%GeneratorPrototype%`, and async-generator prototype objects inherit from `%AsyncGeneratorPrototype%`; those intrinsic prototype objects are realm-owned.

Function bodies reject duplicate lexical names, lexical/var collisions and lexical names that repeat a parameter binding before execution. Blocks, switch clauses, loop heads and catch bindings enforce their corresponding declaration rules. Nested scopes may shadow an outer name; repeated `var` declarations and a parameter/`var` overlap remain valid. In non-strict compatibility code, ordinary block functions may repeat a name, but async and generator declarations may not.

A function with defaults, rest or destructuring parameters cannot contain its own `"use strict"` directive. This applies to arrows, methods, setters, generators and async functions too. Such parameters remain valid in inherited strict code, including class methods, when the body has no own directive. Parenthesized strings, escaped strings and strings after the directive prologue do not activate this rule.

### Loose Equality (`==` and `!=`)

**Implemented; disabled by the recommended profile.** Use `===` and `!==` by default. Enable `--compat-loose-equality` (CLI flag, the `LooseEq` switch of `Engine.Profile`, or `{"compat-loose-equality": true}` in config) when standard loose-equality semantics are required.

When enabled, `==` and `!=` follow [ES2026 §7.2.13 IsLooselyEqual](https://tc39.es/ecma262/2026/multipage/abstract-operations.html#sec-islooselyequal), including `null == undefined`, string/number coercion, boolean-to-number coercion, BigInt/string and BigInt/number comparisons, and object `ToPrimitive` conversion.

When disabled (default), `==` and `!=` are `SyntaxError`s. With `--warning-unsupported-features`, the parser emits the historical warning and recovers by making the expression evaluate to `undefined`:

```text
Warning: '==' (loose equality) is not supported by default in GocciaScript
  Suggestion: Use '===' (strict equality), or enable --compat-loose-equality
  --> script.js:1:10
```

In warning mode, both operands are parsed but not evaluated at runtime (no side effects), and an operand that is a `SyntaxError` with `--compat-loose-equality`, such as `new.target` outside a function, is one here too. Because the entire expression becomes `undefined`, which is falsy, `==`/`!=` in conditions (e.g., `if (a == b)`) will never enter the truthy branch.

Loose equality's type coercion rules are notoriously confusing, which is why the flag is off by default:

```javascript
// All true with --compat-loose-equality
"" == false       // true
0 == ""           // true
null == undefined // true
```

Strict equality requires matching types, eliminating this entire class of bugs.

### `eval()`

**Implemented; off by default.** `GocciaRunner` (host and sandbox mode), `GocciaREPL`, `GocciaTestRunner`, and `GocciaScriptLoaderBare` do not expose `eval`, and no CLI flag or config key turns it on.

`eval` is a security risk — it executes arbitrary strings as code. In an embedded scripting environment, this is especially dangerous. The engine implements direct and indirect eval in every realm (`Goccia.Eval`), and the host that `TGocciaEngine` installs removes `globalThis.eval` (`source/engine/prelude/host.js`), so an embedder has no option to keep it. Only `GocciaTest262Runner`'s conformance host (`Goccia.Test262`) leaves it in place, and adds `evalScript(sourceText)` and `createRealm()` on its private test262 host object so the stock test262 harness can exercise realm semantics.

### `arguments` Object

**Implemented; disabled by the recommended profile.** Prefer rest parameters, or enable `--compat-arguments-object` (CLI flag, the `ArgumentsObject` switch of `Engine.Profile`, or `{"compat-arguments-object": true}` in config). `--compat-non-strict-mode` does not enable `arguments` by itself; it only changes the semantics of an explicitly enabled `arguments` object in sloppy script functions. Strict functions, modules, and functions with non-simple parameter lists create unmapped array-like objects whose indexed entries and `length` reflect the call's argument list without aliasing parameter variables. Sloppy functions with simple parameter lists create mapped arguments exotic objects: indexed properties alias the corresponding parameter binding until the property is deleted, converted to an accessor, or made non-writable. Arrow functions do not create their own `arguments`; they resolve it lexically from the nearest enclosing ordinary function or method that has one. `arguments` is not a reserved keyword, but strict code (the default) rejects binding `eval` or `arguments` in any binding position (declarations, function, class and enum names, binding patterns, `for` heads, `catch`, parameters, pattern-matching bindings, and imports) with `SyntaxError: Unexpected eval or arguments in strict mode`. In non-strict script code (`--compat-non-strict-mode`), parameters, and lexical or function declarations named `arguments`, shadow the implicit object; a `var arguments` refers to it.

### Automatic Semicolon Insertion

**Opt-in.** Semicolons are required by default.

ASI rules are complex and can lead to unexpected behavior:

```javascript
// In JavaScript, this returns undefined due to ASI
return
  { value: 42 }
```

GocciaScript requires explicit semicolons by default, preventing this class of bugs. However, ASI can be enabled as an opt-in feature for greater ECMAScript compatibility:

```bash
# Enable ASI via CLI, or use a subtree goccia.json for tests
./build/GocciaRunner example.js --compat-asi
./build/GocciaTestRunner tests/language/asi
./build/GocciaREPL --compat-asi
```

ASI also interacts with the type syntax; see [Type Annotations](type-annotations.md#automatic-semicolon-insertion-and-type-syntax).

```pascal
// Enable ASI via the engine API
Engine := TGocciaEngine.Create;
try
  Profile := RecommendedProfile;
  Profile.Asi := True;
  Engine.Profile := Profile;
  RunResult := Engine.Run(FileName, Source);
finally
  Engine.Free;
end;
```

When enabled, GocciaScript follows the ECMAScript ASI rules (ES2026 §12.10):

- A semicolon is inserted when a newline separates the current and next token
- A semicolon is inserted before `}` or at EOF, and never in the head of a `for` statement, where it would become one of the header's two semicolons (ES2026 §12.10.1): a line break after `let` there ends nothing, so `for (let⏎x of xs)` declares `x`, in non-strict code too, where `let` can also be a variable's name ([Strictness Guarantees](#strictness-guarantees))
- Restricted productions (`return`, `throw`, `break`, `continue`, `yield`) follow the `[no LineTerminator here]` rules: a bare `yield` with nothing after it on its line yields `undefined` and ends at the line break, so a following line that starts with `+`, `-` or a regular expression starts a new statement (inside brackets, where no statement can end, such a line is a `SyntaxError` at its first token), while a `yield` with an operand on the same line continues when the next line starts with a token that extends that operand, such as a binary `+` or `-`
- Only a newline between two tokens counts, including one inside a multi-line comment. A newline inside a token, such as a multi-line template literal or a string's line continuation, is part of that token: `return`, `throw` or `yield` followed on the same line by a template that spans lines returns, throws or yields the template
- With or without ASI, a line break between `yield` and `*` or before an arrow function's `=>` is a `SyntaxError`, and a line break after `async` before a method name or `*` makes `async` a property name rather than an async method's prefix: an object literal then needs a comma, and in a class body it is a field named `async` that ASI ends. A parameter list on the next line still continues the element, because `(` may follow the name `async` and so no semicolon is inserted before it: `async⏎() {}` in a class body is a method named `async`
- With or without ASI, `static`, `get`, `set`, `*` and decorators have no `[no LineTerminator here]` restriction in a class body, unlike `async` and `accessor`, so a line break after `static` continues the static member: `static⏎x = 1` declares a static field `x`. `static` is the member's own name rather than a modifier only before a token that cannot continue a static element, such as `}`, `;`, `=` or `(`. A decorator cannot follow `static`, `get` or `set`: before `@`, each is a field of its name that needs a semicolon, which ASI supplies at a line break, and otherwise it is a `SyntaxError`. TypeScript's member modifiers, such as `public` and `declare`, are restricted to their line as `async` and `accessor` are ([Type Annotations — Class Members](type-annotations.md#class-members))
- With or without ASI, `is`, `as` and `satisfies` are operators only on the line of their left operand: the pattern-matching draft restricts `is` with `[no LineTerminator here]`, and TypeScript reads `as` and `satisfies` the same way. The `as` that names a matched value in a pattern follows the same rule. At the start of a line each is an ordinary name, so after `const x = 5` a line `is(1)` calls `is`, and after `const ok = x is 5` a line `as(1)` calls `as`. An expression statement ends at the line break with or without ASI. Without ASI, anything else that a semicolon ends (a declaration, `return`, `throw`, `export default`, a class field) is a `SyntaxError` for its missing semicolon when one of them starts the next line. Inside brackets, where no statement can end, the line break is a `SyntaxError` with or without ASI: `String(v` followed by `as number)` fails at the `as`, where the `)` is expected
- With or without ASI, a postfix pattern guard (`Pattern if (...)` without `and`) is read only on the line of its pattern. A line that starts with `if` after a complete pattern is never that pattern's guard. Where a statement can end, the line stands on its own, as an `if` statement or, in a class body, a member named `if`: after an expression statement, which the line break ends with or without ASI, and under ASI after anything else that a semicolon ends (a declaration, `return`, `throw`, `export default`, a class field), which fails for its missing semicolon without it. Inside brackets, a match arm, a `for` head or `catch`, where no statement can end, the line fails at the `if` for the token expected there: `)`, `]`, `}`, `:`, `of`, or the `;` of a `for(init; test; update)` head. A guard on a continuation line uses the draft's `and if (...)` form, with `and` ending the first line or starting the second

### Traditional `for(init; test; update)` Loop

**Implemented; disabled by the recommended profile.** Enable `--compat-traditional-for-loop` (CLI flag, the `ForLoop` switch of `Engine.Profile`, or `{"compat-traditional-for-loop": true}` in config) when a program or conformance suite needs ECMAScript `for(init; test; update)` semantics.

When disabled (default), `for(init; test; update)` is a `SyntaxError`. With `--warning-unsupported-features`, the parser reads the head as this loop reads it, emits the historical warning and recovers by treating the loop as a no-op ([warning mode and loop heads](#warning-mode-and-loop-heads)). When enabled, `for(init; test; update) body` is fully supported:

- `let`/`const` in init create a fresh per-iteration lexical environment per [ES2026 §14.7.4.3](https://tc39.es/ecma262/#sec-forbodyevaluation), so closures captured during iteration N pin to that iteration's binding (the textbook `fns.push(() => i)` case yields `[0, 1, 2]`, not `[3, 3, 3]`).
- `var` in init requires both `--compat-var` and `--compat-traditional-for-loop`, hoists out of the loop, and is shared across iterations (closures all see the final value).
- All header parts are optional (`for(;;){…break}`, `for(;c;){…}`, `for(i;;u)`); comma expressions and destructuring are supported in init/update; `break`/`continue`/`return` unwind as in `for...of`.
- `Goccia.Compiler` keeps the loop's `let` bindings in registers and, only when a closure captures them, closes them into fresh cells before each update (`opClose`), so a loop without closures pays nothing for per-iteration bindings.

The flag exists to run code that depends on JavaScript loop semantics, such as test262 cases or compatibility harnesses. It does not change the default GocciaScript iteration guidance, which remains `for...of`, `for await...of`, or array methods:

```javascript
// Instead of: for (let i = 0; i < items.length; i++) { ... }
for (const item of items) { ... }
items.forEach((item) => { ... });
items.map((item) => transform(item));
items.filter((item) => item.isValid);
items.reduce((acc, item) => acc + item, 0);
```

`break` exits the nearest enclosing `switch`, `for...of`, `for await...of`, enabled traditional `for` loop, enabled `for...in` loop, or enabled `while`/`do...while` loop. `continue` only applies to iteration constructs — `for...of`, `for await...of`, enabled traditional `for`, enabled `for...in`, and enabled `while`/`do...while` — never to `switch`.

#### Which loop a head is

The parser reads a `for` head as it goes, each token with the goal its place gives it ([ADR 0365](adr/0365-a-for-head-is-read-once-by-the-parse.md)). It reads the head's first part, the first binding of a declaration or a target, and the token after it says which loop the head is: `of` a `for...of` head, `in` a `for...in` head, and any other token this loop's head, whose parse goes on from that token to the `;` that ends its init ([ES2026 §14.7.4](https://tc39.es/ecma262/#sec-for-statement), [§14.7.5](https://tc39.es/ecma262/#sec-for-in-and-for-of-statements)). Each token of a valid head is read once, except at the start of a `using` or `await using` declaration: when neither `of` nor `in` follows its name, the two or three tokens up to that name are read again, as this loop's declaration or, in `for (using as T of xs)`, as the target.

A head that starts with a token that begins no target, such as a prefix operator, is this loop's head from that token on while this flag or warning mode is on. While both are off it is read as a target all the same, and that token is `Expected expression`. A head that starts with an `await` operator, where `await` is one, or with a `yield` operator in a generator, is this loop's head then too, and its `SyntaxError` at `for`: `for (await 1; ; )` in a module.

A `/` in a head is read as the parse reads it anywhere else, so a loop whose head holds a division, a regular expression or a template runs: `for (x in await /a;b/.exec(s))` in a module, with `--compat-for-in-loop`. A `for await` head takes a `for...of` head only and is never read as this loop's: one without a `;` of its own is a malformed `for...of` head, and in one with a `;` the token after its first part, or its first token where that begins no target, is `Expected "of" after the left-hand side of a for await loop`. Any other feature that is off, such as `==`, does not change which loop a head is.

#### Heads the parse refuses

A head the parse refuses is a `SyntaxError` either way. Which one depends on whether it has a `;` of its own, at its own depth, outside every bracket and template: this loop's head has two and a `for...in` or `for...of` head has none.

- With one, it is this loop's error, or this loop's `SyntaxError` at `for` while the flag and warning mode are off.
- Without one, it is a `for...in` or `for...of` head, and a `SyntaxError` at the first token that fits no head, with or without this flag, `--compat-for-in-loop` and `--warning-unsupported-features`. It is never reported as this loop and never skipped.

The search for that `;` starts where `of` or `in` would have gone, and an `of` after an operand ends it, so nothing past that `of` counts, a `;` included. A bracket that is not closed leaves no `;` at the head's own depth after it. A token that does not scan has no `;` after it either, and is reported as itself where the parse meets it before any token that fits no head. Each search steps over what an earlier search read: the brackets and template literals it passed whole, or read to the end of the source or to a token that does not scan ([ADR 0388](adr/0388-a-head-search-steps-over-what-an-earlier-one-passed.md)), and a bracket it still had open where it stopped, up to that place ([ADR 0405](adr/0405-a-head-search-steps-over-what-an-earlier-one-read-to-its-stop.md)). So an error deep in a nest of heads is reported in time that grows with the source, not with the square of the nest's depth, also where each level lacks one of its closing brackets, and where the error is followed by a closing bracket that pairs with none, a pair of brackets of two kinds, a token that does not scan or a string that is never closed. ADR 0405 names the shapes this does not cover.

A loop that is off after a head's first part and before its `of`, `in` or `;`, as in an arrow function in an initializer, makes the head around it this loop's `SyntaxError` at its own `for` while the flag and warning mode are off, without a search for its `;`. One inside the first part, as in `for (x[() => { for (;;) {} }] of xs)`, or further on, as in the iterable of `for (const x of [() => { for (;;) {} }])`, is reported at its own `for`. Only a `for...in` head while `--compat-for-in-loop` is off and warning mode is not on is not checked past its `in`: it is that loop's `SyntaxError`, whatever follows, a `;` of its own included. An arrow function before `in` is taken for the target there.

#### Bindings in a head

A token that cannot be a binding where the binding of a `let`, `const`, `var`, `using` or `await using` declaration goes is `Expected variable name`, as for `let let = 1;`. No `let` or `const` declaration in a `for...in` or `for...of` head, nor a `var` one in strict code, may name its binding `let` ([ES2026 §14.7.5.1](https://tc39.es/ecma262/#sec-for-in-and-for-of-statements-static-semantics-early-errors)), and the ES2027 draft applies the same rule to `using` and `await using` (§14.7.5.1). Directly before `in`, `of` or the pattern filter's `is`, the token after `const`, `var` or a `let` that declares, and the `let` after `using` or `await using`, is reported whatever else the head holds, a `;` of its own included.

In non-strict code `let` is a variable unless a binding follows it, as `using` is everywhere. The token after one that is the whole target is reported the same way when it cannot follow an operand: before `of` with a `;` of its own as well, since that `of` ends the search, and before `in` only without one. A token that goes on with an expression there, or ends the head, stands where `of` or `in` goes, as after any other target. Any other token where `of` or `in` goes is `Expected "of" or "in" after the left-hand side of a for loop`; only `in` may follow an initializer.

One head without a `;` goes on with an initializer: `for (var x = init in obj)` in non-strict code ([ES2026 B.3.5](https://tc39.es/ecma262/#sec-initializers-in-forin-statement-heads)), a `for...in` statement. While `--compat-for-in-loop` is off it is reported as one, also when its initializer holds a `/`, and without its initializer being read when an `in` follows that initializer at the head's own depth.

A `let` or `const` declaration whose first binding is named `let`, or such a `var` one in strict code, is this loop's head and `Expected variable name in for-init` at the name in every profile; warning recovery does not skip it ([#3087](https://github.com/frostney/GocciaScript/issues/3087)). A later binding named `let`, as in `for (let a = 1, let = 0; ; )`, is that error with this flag or warning mode, and this loop's error while both are off. In non-strict code `var let` is a valid binding. `using let` is no declaration: `using` is the target, and `let` stands where `of`, `in` or the init's `;` goes.

#### What each head is reported as

"Off" means while this flag and warning mode are both off, and "this loop's error" is its `SyntaxError` at `for`. A head marked "non-strict" needs `--compat-non-strict-mode`, and one with `var` also `--compat-var`. "Expected of or in" stands for `Expected "of" or "in" after the left-hand side of a for loop`.

| Head | Reported as |
|---|---|
| `for (++i; i < n; i++)` | Runs with this flag; skipped with warning mode; otherwise `Expected expression` at `++` |
| `for (await 1; ; )` (module), `for (yield 1; false; )` (generator) | Runs with this flag; skipped with warning mode; otherwise this loop's error |
| `for (x in await /a;b/.exec(s))` (module) | Runs with `--compat-for-in-loop`; skipped with warning mode; otherwise the `for...in` loop's error |
| `for await (x / y)` | Expected of or in at `/`, in every profile |
| `for await (await 1; ; )` | `Expected "of" after the left-hand side of a for await loop` at the second `await`, in every profile |
| `for (a b in c / d)`, ``for (a b in `${c / d}`)`` | Expected of or in at `b`, in every profile |
| `for (a b of #)`, `for (a b of c / d)`, `for (a b of xs; ; )`, `for (a b # of xs)`, `for (a b of xs)` | Expected of or in at `b`, in every profile |
| `for (const x y of xs)` | Expected of or in at `y`, in every profile |
| `for (let i = n / 2 of xs)`, `for (let x = 1 of /a;b/)`, `for (let x = 1 of xs)`, `for (var x = 1 of xs)` (non-strict) | Expected of or in at `=`, in every profile |
| `for (x)` | Expected of or in at `)`, in every profile |
| `for (const -1 of [1, 2) {}` | `Expected variable name` at `-`, in every profile |
| `for (let i = [1; i < 2; i++)` | Expected of or in at `=`, in every profile |
| `for (await / 2 of xs)` | With this flag or warning mode, an unterminated regular expression; off, this loop's error |
| `for (let i = 0; i < ; i++)` | With this flag or warning mode, `Expected expression` at the second `;`; off, this loop's error |
| `for (x = () => { for (;;) {} } of xs)` | With this flag or warning mode, Expected of or in at `=`; off, this loop's error |
| `for (const k in obj extra)`, `for (x in obj; x < 1; x++)` | With `--compat-for-in-loop` or warning mode, `Expected ")" after for...in expression` at `extra` or the `;`; otherwise the `for...in` loop's error |
| `for (() => 1 in obj)` | With `--compat-for-in-loop` or warning mode, `Invalid destructuring target` at the arrow function; otherwise the `for...in` loop's error |
| `for (x => x in obj; ; )` | With this flag or warning mode, `Expected ';' after for-init expression` at `in`; off, this loop's error |
| `for (let let of xs)`, `for (const let in obj)`, `for (using let of xs)`, `for (await using let of xs)`, `for (let let in obj; ; )` | `Expected variable name` at the last `let`, in every profile |
| `for (const class of xs)`, `for (using class of xs)`, `for (const -1 of xs)` | `Expected variable name` at `class` or `-`, in every profile |
| `for (let class of xs)`, `for (let 1 in obj)`, `for (let 1 of xs; ; )` (non-strict) | `Expected variable name` at `class` or `1`, in every profile |
| `for (let 1 in obj; ; )` (non-strict) | With this flag or warning mode, `Expected ';' after for-init expression` at `1`; off, this loop's error |
| `for (let = 1 of xs)` (non-strict), `for (using)` | Expected of or in at `=` or `)`, in every profile |
| `for (var x = 1 in obj)`, `for (var x = 8 / 2 in obj)` (non-strict) | Runs with `--compat-for-in-loop`; skipped with warning mode; otherwise the `for...in` loop's error |
| `for (var x = a b in obj)` (non-strict) | With `--compat-for-in-loop` or warning mode, Expected of or in at `=`; otherwise the `for...in` loop's error |
| `for (let let = 0; ; )`, `for (const let = 0; ; )`, `for (var let = 0; ; )` (strict, `--compat-var`) | `Expected variable name in for-init` at the name, in every profile |
| `for (let a = 1, let = 0; false; )` | With this flag or warning mode, `Expected variable name in for-init` at the second `let`; off, this loop's error |
| `for (var let = 0; false; )` (non-strict) | Runs with this flag; skipped with warning mode; off, this loop's error |
| `for (using let = null; ; )` | With this flag or warning mode, `Expected ';' after for-init expression` at `let`; off, this loop's error |
| `for (let l\u0065t = 0; ; )` | At the name, in every profile: `let is disallowed as a lexically bound name` in non-strict code, `Unexpected strict mode reserved word 'let'` in strict code |

### Warning Mode and Loop Heads

With `--warning-unsupported-features`, the head of every `for` loop is read as it is with `--compat-traditional-for-loop`, `--compat-for-in-loop` and `--compat-var` on, whichever of them is set, so the head's own grammar decides which loop it is, the same for a loop that is skipped and one that runs ([ADR 0358](adr/0358-warning-mode-reads-a-loop-head-as-the-loop-reads-it.md)). Nothing of that reading is left out ([ADR 0365](adr/0365-a-for-head-is-read-once-by-the-parse.md)). A head that reading refuses is the `SyntaxError` it gives there: `for (let i = 0; i < ; i++)` at the second `;`, `for (const k in obj extra)` at `extra`. The early errors that the compiler finds are given for it too: in strict code `for (yield; false;) {}` reports `yield` as a reserved word, as with the loop's own option. A loop of a kind that is off is then skipped with that kind's warning at `for`, and a loop whose head declares with `var` while `--compat-var` is off with the `var` warning at the `var`, after the loop's own warning when its kind is off as well; a `for...of` loop with a `var` head gets the `var` warning alone. So `for (var i = 0; i < n; i++)`, `for (var x of xs)`, `for (var k in obj)`, `for (++i; i < n; i++)` and `for (using of = null; ;)` are skipped. The body is read as the loop's option reads it, and so is a skipped `with` statement's ([warning mode and loop heads](#warning-mode-and-loop-heads)), so a body that begins no statement, `for (;;) ) {}`, is `Expected expression` at the `)`. The code after the loop runs. A skipped head adds no warning for what it holds, such as a function or another loop: the loop's warning stands for it. Without the flag, a loop of a kind that is off is that kind's `SyntaxError` at `for` once its head is read as that kind. A head that starts with a token that begins no target is read as a target all the same, so `for (++i; i < n; i++)` is `Expected expression` at the `++`, and a `var` head while `--compat-var` is off is `Expected expression` at the `var`; one that starts with an `await` or `yield` operator is this loop's `SyntaxError` at `for`. With `--warning-unsupported-features`, a statement whose syntax is off is read by the parser as the option that turns it on reads it, and is then dropped with what it declares ([ADR 0373](adr/0373-warning-mode-reads-a-skipped-statement-as-the-parser-reads-it.md)): a `var` declaration as with `--compat-var`, a `function` declaration or expression as with `--compat-function`, a `while` or `do...while` loop as with `--compat-while-loops`, a `for(;;)` or `for...in` loop as with its own option, its head as above, and a `with` statement as with `--compat-non-strict-mode`. Inside it `var`, `function`, those loops, labels and `==` are read as with their options too, so a statement skipped inside another is read once, with the outer one. A statement those options accept is skipped up to where they end it, and the code after it runs; one they refuse is the `SyntaxError` they give, at the same place, such as a body that begins no statement, a binding declared twice, a private name its class does not declare or a body that is not closed. A skipped statement adds one warning, at the same place as before, in source order, but for a loop whose kind is off and whose head declares with `var`, which keeps its two, and what it holds adds none. The early errors that the compiler finds count among them ([ADR 0408](adr/0408-skipped-code-gets-the-compiler-s-early-errors-from-a-compile-that-is.md)): `while (0) { new.target; }` and `var f = () => super.x;` are a `SyntaxError`, and so is `var yield = 1;`, since `yield` is a reserved word in strict code. What is skipped leaves nothing in the compiled code, in coverage or in a profile. A skipped statement declares nothing, so a name it declares that another declaration or export declares too is not refused, as `let x; var x = 1;` skips the `var`, and `export { x }` of a name only a skipped statement declares is refused. A skipped `for` loop's head is read as above, before the loop is known to be skipped, so a label or a `var` in a function in it is read as warning mode reads code that runs, stripped or skipped. A `with` statement inside it is read as non-strict code, as its option reads it. A top-level `await` or a direct `eval` inside it does not mark the program, since neither runs, though [entry source type detection](#modules) still sees them. Its nesting counts toward the parser's nesting limit, as that of code that runs does.

### `for...in` Loop

**Implemented; disabled by the recommended profile.** Enable `--compat-for-in-loop` (CLI flag, the `ForIn` switch of `Engine.Profile`, or `{"compat-for-in-loop": true}` in config) when a program or conformance suite needs ECMAScript property enumeration semantics.

When disabled (default), `for...in` declaration and assignment-target forms are `SyntaxError`s. With `--warning-unsupported-features`, the parser reads the head as this loop reads it, emits the historical warning and recovers by treating the loop as a no-op ([warning mode and loop heads](#warning-mode-and-loop-heads)). When enabled, declaration-head loops such as `for (const key in object) body` / `for (let key in object) body` and assignment-target loops such as `for (key in object) body` are supported:

- The right-hand side follows ECMAScript `ForIn/OfHeadEvaluation`: `null` and `undefined` produce an empty loop; other primitives are boxed with `ToObject`.
- The loop enumerates enumerable string property names, including inherited enumerable properties, and never returns symbol keys.
- A property name appears at most once. An own property shadows a prototype property with the same name even when the own property is non-enumerable.
- `var` declaration heads, including destructuring heads, require both `--compat-var` and `--compat-for-in-loop`; the bindings hoist out of the loop and are shared across iterations. At script top level, even an empty `for (var name in {}) {}` instantiates the same non-configurable global-backed `var` binding as any other script `var`.
- `break`, `continue`, and `return` unwind as they do in other supported loops.

New GocciaScript code should usually prefer `Object.keys(obj)`, `Object.entries(obj)`, or explicit `for...of` over property names:

```javascript
for (const key of Object.keys(obj)) {
  // ...
}
```

### `while` and `do...while`

**Implemented; disabled by the recommended profile.** Enable `--compat-while-loops` (CLI flag, the `WhileLoop` switch of `Engine.Profile`, or `{"compat-while-loops": true}` in config) when a program or conformance suite needs ECMAScript `while` or `do...while` semantics.

When disabled (default), `while` and `do...while` syntax is a `SyntaxError`. With `--warning-unsupported-features`, the parser emits the historical warning and recovers by treating each loop as a no-op, once it has read the loop as `--compat-while-loops` does ([warning mode and loop heads](#warning-mode-and-loop-heads)); what its body holds adds no warning of its own. When enabled, both loop forms are supported:

- `while (condition) body` evaluates the condition before each iteration and skips the body when the initial condition is falsy.
- `do body while (condition);` runs the body once before testing the condition.
- `break`, `continue`, and `return` unwind as they do in other supported loops.
- Timeouts and instruction limits are checked during loop execution.

```javascript
let i = 0;
let sum = 0;

while (i < 5) {
  sum += i;
  i++;
}

do {
  sum++;
} while (sum < 20);
```

### `with` Statement

**Implemented for compatible script source; disabled by the recommended profile.** Use explicit property access by default, or enable `--compat-non-strict-mode` (CLI flag, the `NonStrict` switch of `Engine.Profile`, or `{"compat-non-strict-mode": true}` in config). Module source remains strict even when this flag is enabled. When enabled in script source, `with (object) statement` evaluates the object expression, converts it with `ToObject`, and resolves unqualified identifiers through that object before falling back to outer lexical scopes. `Symbol.unscopables` is honored. Calls to functions resolved through the object environment use that object as `this`, closures created inside the body retain the object environment, and writes through non-writable or setter-less object properties silently keep the original value instead of throwing.

When disabled (default), script-source `with` is a `SyntaxError`. With `--warning-unsupported-features`, the parser emits the historical warning and recovers by treating the statement as a no-op, once it has read it as `--compat-non-strict-mode` does ([warning mode and loop heads](#warning-mode-and-loop-heads)). Module-source `with` is always a strict-mode `SyntaxError`, even with warning recovery enabled. `with` creates ambiguous scope and is forbidden by JavaScript strict mode, so new GocciaScript code should prefer explicit property access. The keyword is reserved (it cannot be used as a variable name), but it can be used as a property name (for example, `obj.with`).

### Non-Strict Assignment Semantics

By default, assigning to a read-only property, setter-less accessor, or non-extensible object throws `TypeError`. With `--compat-non-strict-mode` in script source, failed ordinary object and global object writes are ignored instead. The assignment expression still evaluates to the assigned value, matching ECMAScript non-strict `[[Set]]` behavior. Setters that throw still propagate their error, and property access through `null` or `undefined` still throws `TypeError`.

### `delete` Semantics

By default, GocciaScript follows strict delete behavior: deleting an unqualified identifier is an error, and deleting a non-configurable property throws `TypeError`. With `--compat-non-strict-mode` in script source, legacy non-strict delete return values are enabled. `delete name` returns `false` for declared bindings, deletes configurable global object properties when the identifier resolves there, and returns `true` for unresolvable names. `delete obj.prop` and `delete obj[key]` return `false` for non-configurable properties instead of throwing. Accessing a property through `null` or `undefined` still throws `TypeError`.

### Labeled Statements

**Implemented; disabled by the recommended profile.** Enable `--compat-label` (CLI flag, the `Labels` switch of `Engine.Profile`, or `{"compat-label": true}` in config) when a program or conformance suite needs ECMAScript labeled control flow.

When disabled (default), labeled statements are `SyntaxError`s. With `--warning-unsupported-features`, the parser emits the historical warning, strips the label, and parses the labeled statement:

```text
Warning: Labeled statements are not supported by default in GocciaScript
  Suggestion: Put the loops in a function and return from it, or enable --compat-label
  --> script.js:1:1
```

In warning mode, the labeled statement itself (the statement after the `:`) is still parsed and executed normally. For example, `myLabel: x = 2;` strips the label and executes `x = 2;`. If the labeled statement is itself unsupported (e.g., `outer: for (...)`), both a label warning and a loop warning are emitted. A `break` or `continue` to a stripped label is read without its label where that leaves the same statement: where the label is one of those the innermost loop around it carries, or, for `break`, the innermost loop or `switch`. So `outer: for (const x of xs) { if (x) break outer; }` runs as `break;`. Any other such jump is a `SyntaxError` at its label, as without the label it would leave another statement or none: `outer: for (const x of xs) { for (const y of ys) { break outer; } }` is `'break outer' needs labeled statements (--compat-label): 'outer' is not a label of the innermost loop or switch around it`, and so are a `break` out of a labelled block and a `break` to a loop from inside a `switch` in it. So a program never runs with another meaning than under `--compat-label`. A stripped label is refused where `--compat-label` refuses it, such as a reserved word where it stands, a duplicate label, a label on a lexical declaration or on an async or generator function, though its own checks come before a later parse error, and inside a skipped statement labels are read with `--compat-label` on ([warning mode and loop heads](#warning-mode-and-loop-heads)).

When enabled, labels can target `break` and `continue` statements:

- `break label;` exits the matching enclosing labeled statement, including labeled blocks, `switch`, `for...of`, `for await...of`, traditional `for(;;)` with `--compat-traditional-for-loop`, `for...in` with `--compat-for-in-loop`, and `while`/`do...while` with `--compat-while-loops`.
- `continue label;` targets matching enclosing iteration statements only: `for...of`, `for await...of`, traditional `for(;;)` with `--compat-traditional-for-loop`, `for...in` with `--compat-for-in-loop`, and `while`/`do...while` with `--compat-while-loops`.
- A label is any ECMAScript `LabelIdentifier`, including contextual words such as `as`, `from` and `async`. `let`, `static` and `yield` are labels only in non-strict code (`--compat-non-strict-mode`), and `yield` never is one directly inside a generator's own body; reserved words such as `enum` never are.

With `--compat-function` and `--compat-non-strict-mode`, sloppy labeled function declarations follow the same Annex B compatibility rules as unlabeled block-level function declarations. Direct sloppy labeled function declarations are valid, but a labeled function declaration cannot be the immediate body of `if`, `else`, `with`, or an iteration statement; wrap it in a block if that legacy shape is required.

### Generators and Iterators

Generator method shorthand (`*method()` and `async *method()`) is supported by default. Generator function syntax (`function*` and `async function*`) is supported only when `--compat-function` is enabled. Iterator protocol and Iterator Helpers are also implemented, including the Stage 4 [Iterator Includes](https://github.com/tc39/proposal-iterator-includes) consuming search method. `Iterator.prototype.includes(searchElement, skippedElements?)` compares with SameValueZero; `skippedElements` must be an integral Number from zero through `Number.MAX_SAFE_INTEGER`, or positive `Infinity`, and is not coerced. Finding a match closes the iterator, while normal exhaustion does not perform an additional close.

## Intentional Divergences from ECMAScript

These are deliberate differences from standard ECMAScript behavior, not missing features.

### Annex B Web-Browser Legacy Features

**Off by default for new surfaces.** Annex B covers legacy web-browser compatibility behavior and is not part of the core ECMAScript language, but test262 tests it and GocciaScript's conformance target includes it. The divergence is the default profile: a new Annex B surface goes behind `--compat-annex-b` (the `AnnexB` switch of `Engine.Profile`, `TLangProfile`, and the `"compat-annex-b"` config key), off by default; the test262 runner's profile has it on. An Annex B surface that has not shipped yet is a conformance gap, not a divergence.

Behind `--compat-annex-b`: the global functions `escape` and `unescape` (ES2026 B.2.1.1 and B.2.1.2). `escape` leaves the ASCII letters, digits and `@*_+-./` as they are and writes every other code unit as `%XX` below U+0100 and as `%uXXXX` from U+0100, in uppercase hex, so each half of a surrogate pair, and a lone surrogate, is written on its own. `unescape` turns `%uXXXX` and `%XX` back into the code unit they name, with hex digits in either case, and leaves a `%` that does not start a whole sequence as it is. Both convert their argument with ToString (a Symbol throws a `TypeError`), are writable, non-enumerable and configurable properties of the global object with `length` 1, are not constructors, and are on the global object of every realm the host makes, `ShadowRealm`s included.

Also behind `--compat-annex-b`: HTML-like comments (ES2026 B.1.1, `sec-html-like-comments`). In Script code `<!--` starts a single-line comment anywhere, and `-->` starts one at the start of a line, at the start of the source, or after a multi-line comment that contains a line terminator. Script code is every Script-goal parse: a Script entry, an explicit or a detected one; a function body the engine compiles on its first call; direct and indirect `eval` code and `ShadowRealm.prototype.evaluate` code; and a `Function` constructor's parameters and body. B.1.1 excludes the Module goal, so a module never reads them, with the flag or without: there `<!--` is the operators `<`, `!` and `--`, so `2 <!--b` compares `2` with `!--b`. A detected entry is read with them until its goal is known; when it settles on Module after reading one, it is parsed again as a Module without them, as a detected Module is parsed again strictly under `--compat-non-strict-mode` ([Entry source type](#modules)). When the Script reading fails after reading an HTML-like comment, the entry is read again as a Module, and runs as one when that reading parses and has module syntax: `if (a <!--b) {}` beside an `export` is `a < !--b` there. Otherwise the Script reading's `SyntaxError` is reported; a line-leading `-->` never parses in a Module, so it always ends that way ([ADR 0227](adr/0227-detection-reads-a-module-when-an-html-like-comment-fails-the-script-reading.md)). An entry the Script reading parses stays a Script, so one with module syntax after `<!--` on the same line, such as `2 <!--b; export { b };`, runs as a Script; `--source-type=module` reads it as a Module. Without the flag no parse reads them. [ADR 0222](adr/0222-html-like-comments-are-read-in-script-code-only-under-compat-annex-b.md) records the decision.

The Annex B surfaces that already ship stay as they are, except HTML-like comments, which moved behind `--compat-annex-b` ([ADR 0222](adr/0222-html-like-comments-are-read-in-script-code-only-under-compat-annex-b.md)). Always on: `String.prototype.substr`; the HTML methods `anchor`, `big`, `blink`, `bold`, `fixed`, `fontcolor`, `fontsize`, `italics`, `link`, `small`, `strike`, `sub` and `sup` (B.2.2.2 to B.2.2.14); `String.prototype.trimLeft` and `trimRight`; `Date.prototype.getYear`, `setYear` and `toGMTString` (B.2.3); `RegExp.prototype.compile`; and the legacy RegExp pattern grammar (B.1.2) in a pattern without the `u` or `v` flag: identity escapes such as `\a` for `a`, legacy octal escapes such as `\101`, `\8` and `\9` as identity escapes when the pattern has fewer groups, an incomplete `\x` or `\u` escape and a `\c` without a control letter as literal characters, a digit or `_` after `\c` in a character class (`[\c0]` is U+0010, the character's code modulo 32), a lone `{`, `}` or `]`, a quantified lookahead such as `(?=a)*`, and a class range with a class escape such as `[\d-a]`, which also matches `-`. Behind existing flags: block-level and `if`-clause function declarations under `--compat-function` plus `--compat-non-strict-mode` ([`function` Keyword](#function-keyword)), labeled function declarations under `--compat-label`, `--compat-function` and `--compat-non-strict-mode` ([Labeled Statements](#labeled-statements)), a `var` that redeclares a simple catch parameter under `--compat-var`, an initializer in a `for (var x = init in obj)` head (B.3.5) under `--compat-non-strict-mode`, `--compat-var` and `--compat-for-in-loop`, and a call as an assignment target (B.3.9), such as `f() = 1`, which calls `f` and then throws a `ReferenceError`, in non-strict code under `--compat-non-strict-mode`. The engine has the `[[IsHTMLDDA]]` slot (B.3.6), and only the test262 host's `$262.IsHTMLDDA` object has it. `Object.prototype.__proto__` and the legacy accessor helpers (`__defineGetter__` and its siblings) are always on as well; they moved from Annex B into the main specification in ES2022. Also always on, though not Annex B: the legacy static properties of `RegExp` (`RegExp.$1` to `RegExp.$9`, `input` and `$_`, `lastMatch` and `$&`, `lastParen` and `$+`, `leftContext` and ``$` ``, `rightContext` and `$'`), from the Stage 3 [Legacy RegExp features](https://github.com/tc39/proposal-regexp-legacy-features) proposal. [ADR 0177](adr/0177-annex-b-is-part-of-the-test262-conformance-target.md) records the policy and the surfaces that shipped when it was written.

### Legacy Global Number Helpers

**Shimmed for ECMAScript compatibility.** Prefer `Number.parseInt`, `Number.parseFloat`, `Number.isNaN`, and `Number.isFinite` in new code.

In ECMAScript, these exist as both global functions and as `Number` static methods. `parseInt` and `parseFloat` are identical to their `Number.*` counterparts. However, the global `isNaN` and `isFinite` have legacy coercion behavior (e.g., `isNaN("abc")` returns `true` because it coerces the string to a number first), while `Number.isNaN` and `Number.isFinite` are stricter — they return `false` for any non-number argument.

GocciaScript installs the global names through Goccia.shims so legacy ECMAScript code and test262 cases see the standard surface. The default recommendation remains explicit `Number.*` calls in userland code:

```javascript
Number.parseInt("10", 10);
Number.isNaN(value);

// Shimmed legacy globals still exist:
parseInt("10", 10);
isNaN("abc"); // true, because the global form coerces
```

### Nesting Depth

**Limited to 1,024 levels of nesting and a syntax tree 4,096 levels tall.** ECMA-262 sets no limit on how deeply source nests, but parsing and compiling nested source recurses on the native stack, so every engine has one. GocciaScript counts a level of nesting for each nested statement; each expression in an operand position (an array element, a property value, a call argument, a template substitution, a parenthesized expression, an arrow body, a conditional branch, an assignment's right-hand side); and each prefix operator, `new`, `**` operand, `extends` clause, binding pattern and match pattern. Types are erased. An expression in one, such as a computed key or a parameter's default, whose own types hold such expressions again, is counted apart from those levels, against the same limit; where the parser steps over the type without entering the expression, it is not counted, and more of them may nest. Past 1,024 the parser reports `SyntaxError: Nesting exceeds the supported limit of 1024 levels`. Operator, member, call and type assertion chains (`a + b + c`, `a.b().c`, `x!`, `x as T`) are parsed in a loop and are not nesting, but the tree they build is as tall as the chain is long and every later pass walks it recursively. So the syntax tree of a statement may be at most 4,096 levels tall, counting each level of nesting and each link of a chain (a method call `.m()` is two links); a taller one is `SyntaxError: Nesting, counting each link of operator and call chains, exceeds the supported limit of 4096 levels`. The parser bounds the height from below each level up, adding all the links parsed directly inside the level, so chains that sit side by side in one expression (`a.b + c.d`) count together. Lists do not count: the statements of a block, array elements, call arguments and comma-separated expressions can be as long as memory allows. Both limits apply in the runner, the bundler and the test runner, where a deep or long enough program used to crash the process; the WebAssembly build has lower ones, 256 and 1,536 ([WebAssembly](webassembly.md#how-a-run-differs)). Where the engine compiles lazily, its default ([Bytecode VM](bytecode-vm.md#overview)), the pre-parser reads the whole file first and applies the nesting limit and the stack guard too, so the files refused for their nesting are the ones the parser refuses, whether or not the nested code is ever called. The limit on the tree's height is applied by the parser alone, and the parser reads the body of a function that is compiled lazily when the function is first called: such a function, when its body is too tall, throws the `SyntaxError` at that call. Real code stays far below them: in the bundles the benchmarks run (Web Tooling, JetStream, are-we-fast-yet) and 542 distinct npm files, the deepest nesting is 172 levels and the tallest tree 1,339, from a chain of 658 `.addRange(a, b)` calls in the Unicode tables that Babel bundles.

Source parsed, or a pattern compiled, on a small native stack or where the stack is already deep, such as `ShadowRealm.prototype.evaluate` or `new RegExp` at the bottom of a deep recursion, can run out of stack before 1,024 levels of nesting or a tree 4,096 levels tall. It then fails with `SyntaxError: Nesting is too deep for the native stack that is left` instead of overflowing. A tree of 4,096 levels takes about 3 MiB of stack; the deepest nesting and the tallest tree of real code named above fit in a stack of 1 MiB. Matching recurses once per nested lookaround, so a pattern compiled earlier and matched at the bottom of a deep recursion can run out of stack too; the match then throws `RangeError: Maximum call stack size exceeded`, as a call past the call stack limit does, since the pattern itself is valid. The first call of a function whose body the engine compiles only then throws that `RangeError` too when more than a quarter of the stack is in use, and the `SyntaxError` otherwise. Regular expression patterns share the limit; see [Regular Expressions](#regular-expressions) and [Embedding — Call Stack Depth Limit](embedding.md#call-stack-depth-limit).

### Function Size

**Each function's registers are limited to 16 bits.** An instruction is 64 bits: an 8-bit opcode, two 16-bit operands and a 24-bit one (`Goccia.Instructions`). Registers are 16-bit operands, so one function, the top level of a script or module included, may use at most 65,535 registers and local bindings; a call passes at most 65,535 arguments and a tagged template at most 65,534 substitutions. A function past one of them is a `SyntaxError` (`Too many local bindings in one function: more than 65535`, `Too many arguments in one call: more than 65535`, and so on). A function may capture at most 8,388,608 bindings of the functions around it; one that captures more is a `SyntaxError` (`Too many upvalues in one function: more than 8388608`). Constants, inline caches and nested functions are numbered by the 24-bit operand, so a function may hold 16,777,216 of each, but 8,388,608 for the names of accessors, `super` properties and names read inside `with`, and 4,194,304 for names written inside `with` or declared by a direct `eval`'s code, which an instruction keeps beside a flag; past one of them it is a `SyntaxError` too (`Too many constants in one function: more than 16777216`, and so on). A direct `eval` call is one too when its function already holds 16,777,215 constants, as the call keeps one more of its own. A name read or written inside more than 64 `with` statements is a `SyntaxError` too (`Too many with statements around one name: more than 64`). An object literal with 70,000 distinct property names compiles. A module may import 16,777,216 bindings, and 8,388,608 imported and exported ones in all when it exports any; and one thread compiles at most 8,388,607 tagged templates, in whichever functions they stand. A jump's offset is the signed 24-bit operand, which reaches from 8,388,608 instructions back to 8,388,607 ahead; a jump that spans more, such as an `if` around an array literal of 4,195,000 elements, goes through islands of jumps the compiler places in the function every 4,194,304 instructions ([Bytecode VM](bytecode-vm.md#instruction-format)), so that operand no longer limits how far a branch or loop reaches. Two limits remain for a function that long. One in which millions of such jumps to different targets cross one group of islands is a `SyntaxError` (`function is too large: a jump spans more instructions than the bytecode can encode`). And a bytecode file is limited to 64 MiB, less than such a function takes, so it runs from source and is refused as a `.gbc` file ([Bytecode loading](bytecode-loading.md#validation)). Nothing else about a literal is limited: an object or array literal, an untagged template and an array binding pattern can be as long as memory and the limits above allow.

## Strictness Guarantees

GocciaScript operates in an implicit strict mode (see [Errors](errors.md) for the full error type reference). Three kinds of code are non-strict, each unless it has a `"use strict"` directive (one of the string statements it starts with, not only the first): script source under `--compat-non-strict-mode`, where a class, its name included, a function with that directive and an import binding stay strict; and, in every profile, the body of a function that the `Function` constructor or one of its generator and async counterparts (`GeneratorFunction`, `AsyncFunction`, `AsyncGeneratorFunction`) made, and the source given to `ShadowRealm.prototype.evaluate`. Such a body or source is parsed as code of its own (ES2026 §20.2.1.1.1 CreateDynamicFunction; the ShadowRealm proposal's PerformShadowRealmEval), so it is non-strict also when strict code or a module made the call. Strict code guarantees the following, and "non-strict" below means any of the three:

- All variables must be declared before use; in non-strict code an assignment to an undeclared name creates a global property instead.
- Duplicate parameter names are forbidden.
- Binding or assigning to `eval` or `arguments`, and a legacy octal escape (`\1`, `\07`, `\0` before a digit), `\8` or `\9` in a string literal that is an expression, a property, class member or destructuring key, an enum member name, a module specifier, an import or export name, or an import attribute's key or value, is a `SyntaxError` unless the code is non-strict. A string in a type annotation (`type T = "\1"`, a string-named member of an interface or of an object type) is erased with the annotation and is not checked. A type-only import specifier (`import { type eval }`) binds no variable and may have either name, as in TypeScript.
- Temporal Dead Zone is enforced for `let`/`const`. `let` starts a declaration and is never a variable's name unless the code is non-strict. In non-strict code `let` can also name a variable, and after `for (` the grammar's lookahead decides which it is (ES2026 §14.7.4, §14.7.5). Before a binding (a name, `[` or `{`) `let` declares it, on the same line or a later one, with or without `--compat-asi`: `for (let of of xs)`, `for (let of in obj)` and `for (let of = 0; ; )` declare a binding named `of`. Before anything else `let` is the variable: `for (let in obj)`, `for (let; ; )`, `for (let = 0; ; )` and `for (let.x in obj)`. The target of a `for...of` or `for await...of` loop may not start with `let`, so `for (let.x of xs)` is a `SyntaxError`, and so is `for (let of xs)`, which declares nothing and would assign to `let`. A `let`, `const` or `using` declaration whose binding is written `let` is a `SyntaxError`, in strict code or not: `for (let let of xs)` is reported at the second `let` (see [Traditional `for(init; test; update)` Loop](#traditional-forinit-test-update-loop)). A binding's name is compared with its escapes resolved (its StringValue, ES2026 §13.1.2), so a binding written `l\u0065t` is named `let` as well: `let l\u0065t = 1;`, `const [l\u0065t] = [1];`, `for (const l\u0065t of xs)`, `using l\u0065t = resource;` and a `let` or `const` binding or an `as` name in a match pattern (`x is let l\u0065t`, `x is 1 as l\u0065t`) are each a `SyntaxError` at that name. Non-strict code reports `let is disallowed as a lexically bound name` ([ES2026 §14.3.1.1](https://tc39.es/ecma262/#sec-let-and-const-declarations-static-semantics-early-errors) and §14.7.5.1; the ES2027 draft for `using`, and the pattern matching draft for a match pattern), in a loop head also while that loop's option is off, and warning recovery does not skip it. Strict code reports the reserved word, `Unexpected strict mode reserved word 'let'`, in a loop head also while that loop's option is off, and warning recovery does not skip it ([#3087](https://github.com/frostney/GocciaScript/issues/3087)). An import binding is a binding in module code, which is strict, so `import { x as l\u0065t }`, `import l\u0065t`, `import * as l\u0065t` and `import { l\u0065t }` are each `Strict mode code must not bind reserved word 'let'` at the name, the error the other strict mode reserved words get there, and so is a type-only specifier, `import { type x as l\u0065t }`, which TypeScript 5.9 refuses as well although it binds no value ([#3086](https://github.com/frostney/GocciaScript/issues/3086)). An `import type` statement, which is erased, checks its names the same way in each of its forms, `import type l\u0065t = require("m")` included, as TypeScript does (TS1214), and `let` written without an escape is refused at an import binding as well ([#3641](https://github.com/frostney/GocciaScript/issues/3641)). An export name is an IdentifierName, so `export { a as l\u0065t }` stays valid. An entry that [detection](#modules) finds to be a module is strict code under `--compat-non-strict-mode` too, and reports the reserved word; one that stops on a later error before detection has read an `import`, an `export` or a top-level `await` reports the name as non-strict code does (a decorated `export` is read only once its whole statement is parsed). The escape changes nothing else about what `let` may name in non-strict code: a `var`, a function, a parameter, a catch parameter or a label.
- `const` reassignment throws `TypeError`.
- Accessing undeclared variables throws `ReferenceError`.
- Assigning to read-only properties, setter-less accessors, or non-extensible objects throws `TypeError` unless the code is non-strict.
- Deleting an unqualified identifier or non-configurable property is an error unless the code is non-strict.
- `this` is `undefined` in standalone function calls unless the called function is non-strict.
- A module's own code remains strict regardless of `--compat-non-strict-mode`.
- Symbol values cannot be implicitly converted to strings or numbers — throws `TypeError`.

### `this` Binding (Strict Mode Semantics)

GocciaScript follows ECMAScript strict mode `this` semantics:

| Context | `this` value |
|---------|-------------|
| Module level (module source) | `undefined` |
| Script top level (selected by [entry source type](#modules), or `--source-type=script`) | `globalThis` |
| Arrow function | Inherited from lexical (enclosing) scope |
| Shorthand method (`method() {}`) | Call-site object (the receiver) |
| Class method | Call-site object (the instance) |
| Getter/setter | Call-site object |
| Standalone function call | `undefined` by default; `globalThis` for an ordinary function that is [non-strict](#strictness-guarantees) |
| `fn.call(thisArg)` / `fn.apply(thisArg)` | Explicit `thisArg`; nullish `thisArg` becomes `globalThis` for an ordinary function that is non-strict |
| `fn.bind(thisArg)` | Bound `thisArg` |

Arrow functions **never** receive their own `this` — they always inherit from their defining scope:

```javascript
// Module source (.mjs, an entry with import/export, --source-type=module, or an imported module)
const obj = {
  value: 42,
  arrow: () => typeof this,     // "undefined" — arrow inherits module-level this ("object" in a script, where this is globalThis)
  method() { return this.value; } // 42 — shorthand method uses call-site this
};

const outer = {
  value: 10,
  nested() {
    const fn = () => this.value;  // 10 — arrow inherits method's this
    return fn();
  }
};
```
