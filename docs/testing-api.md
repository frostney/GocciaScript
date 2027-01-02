# Test Framework API

<!-- doc-length-limit: 930 -->

*Assertions, mocks, lifecycle hooks, async patterns, and cross-runtime compatibility.*

## Executive Summary

- **Test file structure** --- Each test file is a standalone JavaScript file using `describe`/`test` blocks with nested suites composing names via ` > ` separators
- **Assertion API** --- `expect(value)` chains with `.toBe()`, `.toEqual()`, `.toThrow()`, `.toContain()`, `.toMatch()`, `.not`, and other matchers for equality, type, comparison, and collection checks; `expect.extend` adds your own ([Custom Matchers](testing-custom-matchers.md))
- **Mock functions** --- `mock()` creates tracked mock functions and `spyOn()` wraps existing methods; both record calls, arguments, return values, and support configurable behavior
- **Lifecycle hooks** --- `beforeAll`/`afterAll` run once per suite, `beforeEach`/`afterEach` run around every test and are inherited by nested suites, and `onTestFinished` registers per-test cleanup
- **Async patterns** --- Tests can be `async` functions or return Promises; `.resolves`/`.rejects` matchers unwrap Promises for Vitest/Jest-compatible assertions
- **Vitest is the compatibility target** --- The testing API aims at being an exact Vitest drop-in, so Vitest decides what a matcher, hook, or accounting rule is *supposed* to do; bun is a fast proxy whose expect differs from Vitest's often enough that it cannot decide (see [Differential Testing](differential-testing.md)). Known deliberate divergences remain around `mock()`/`spyOn()` globals, `Math.clamp`, and emoji identifiers

## Writing Tests

### Test File Structure

Each test file is a standalone JavaScript file using the built-in test framework:

```javascript
describe("Feature Name", () => {
  test("should do something specific", () => {
    const result = someOperation();
    expect(result).toBe(expectedValue);
  });

  test("should handle edge case", () => {
    expect(() => {
      riskyOperation();
    }).toThrow(RangeError);
  });

  describe("sub-feature", () => {
    test("nested test", () => {
      expect(1 + 1).toBe(2);
    });
  });
});
```

Nested `describe` blocks compose their suite names with ` > ` separators. In the example above, the nested test's suite name would be `"Feature Name > sub-feature"`. A `describe` function is not called where `describe` is, but once the file's own code and the work it left have run: each suite's function is called in the order the suites were registered, a nested suite's once its parent's has finished, as Vitest 4.1.10's collector calls them. A function that returns a promise, an `async` one say, is awaited before the next is called, so the tests and hooks it registers after an `await` are its suite's, in registration order ([ADR 0392](adr/0392-describe-callbacks-run-after-the-file-and-an-async-one-is-awaited.md)). A function that throws or rejects fails the file, and none of it runs, as in Vitest. A suite that the work a function left registers is collected in turn. One that never settles, or that `--describe-timeout` ends, aborts its suite: its tests do not run, a suite error fails the file and the rest of the file runs (Vitest has no such timeout and waits for ever); a function that resumes after that still registers what it calls into the suite then being collected. Once a function's wait has run an interval, `--describe-timeout` no longer times it, as `--test-timeout` does not a test's, and the file's `--timeout` ends it. A `test` or `describe` called inside a test or its `beforeEach` hook fails that test with Vitest's message (`Calling the test function inside another test function is not allowed…`), and one called anywhere else once the tests run throws, as it could never run.

### Importing the API

`GocciaTestRunner` injects the whole testing API as globals, matching Vitest's `globals: true`, so a suite needs no imports. The same API is also importable from `goccia:test`, which is the canonical spelling in documentation:

```javascript
import { describe, expect, mock, spyOn, test } from "goccia:test";
```

The module exports everything the globals do — `describe`, `test`, `it`, `expect`, `beforeAll`, `beforeEach`, `afterEach`, `afterAll`, `onTestFinished`, `onTestFailed`, `mock`, `spyOn`, and `runTests` — and the imported `test` and `describe` carry their modifiers (`.each`, `.for`, `.skip`, `.only`, `.todo`, `.skipIf`, `.runIf`). Both spellings drive the same registry, so a mock created through the import is assertable through the global `expect` and the other way round.

#### Availability per binary

The testing API is installed by `InstallTestingAPI` (`Goccia.HostAPI`), which runs the `goccia:test` prelude (`source/engine/prelude/testing.js`). In `GocciaTestRunner` it defines the globals and registers the `goccia:test` module. Every other host that installs the runtime registers `goccia:test` module-only: the first import that resolves installs the API without any testing global. A script that never imports it pays only for the intrinsics the library captures when the host installs its globals (about 20 KB of the GC heap, and about 17 KB more of a `--max-memory` budget), so that the API it later makes uses the realm's own built-ins however the script changed them.

| Binary | `goccia:test` | Testing globals |
|---|---|---|
| `GocciaTestRunner` | Yes | Yes |
| `GocciaRunner` (host and sandbox mode) | Yes | No |
| `GocciaREPL` | Yes | No |
| `GocciaBenchmarkRunner` | Yes | No |
| `GocciaScriptLoaderBare` | No — attaches no runtime | No |

The [timer surface](#fake-timers) — `goccia:timers` and the `setTimeout` family — is installed with the host unless the host turns it off (`TGocciaEngine.ExposeTimers`). `GocciaBenchmarkRunner` and `GocciaScriptLoaderBare` turn it off, and so does `GocciaRunner`, in sandbox mode too, without [`--virtual-timers`](virtual-timers.md); `GocciaTestRunner` and `GocciaREPL` keep it. The timers are deterministic and carry no ambient authority either way.

An embedder sets `TGocciaEngine.TestMode` for the test framework's host behaviour (no process exit on an uncaught error, the `vitest` shim below) and calls `InstallTestingAPI` after `TGocciaEngine.PrepareHost` to get the API, which installs the testing globals. An embedder that wants Vitest-style tests by import only leaves `TestMode` off and opts in to the shim instead ([below](#the-vitest-compatibility-shim)).

The reporter writes its per-test markers (failures, todo, skipped) and, outside the runner, the `=== Test Results ===` block straight to standard output, not through the console builtin. A file's failure outside a test, such as a `describe` callback that throws or times out, has no marker of its own: `GocciaTestRunner` names it in its summary's `Failed Tests:` line, as the JSON report's `failedTests` names it ([How the GocciaTestRunner Works](testing.md#how-the-gocciatestrunner-works)), and the `=== Test Results ===` block of `runTests()` lists it under `Failed Tests:`. The reporter is on when the host sets the `TestReporterOn` thread variable in `Goccia.HostAPI`: `GocciaTestRunner` sets it except in its `--output=json` and `--output=compact-json` modes, and `GocciaRunner` except in those modes and `--silent`, so the reporter never precedes a JSON envelope. Its sandbox mode leaves it off, as the sandbox's console is captured. Muting loses no information: the run's report, or the `runTests()` result, still carries the counts and failure messages.

#### Running an imported suite outside the runner

`describe` and `test` only *register* — they never execute on their own. Under `GocciaTestRunner` the runner drives execution after the file is evaluated. A `GocciaRunner` script has no such driver, so registrations would simply sit in the root suite and nothing would run. `runTests` is the entry point that closes that gap:

```javascript
import { expect, runTests, test } from "goccia:test";

test("adds", () => {
  expect(1 + 1).toBe(2);
});

const results = runTests({ showTestResults: false });
if (results.failed > 0) {
  throw new Error(`${results.failed} test(s) failed`);
}
```

`runTests` executes everything registered so far, running the jobs and timers the tests leave until none is left, prints its report unless `showTestResults` is `false`, and returns a result object whose `passed`, `failed`, `skipped`, `totalTests`, `totalRunTests`, `assertions` and `suiteErrors` are counts (numbers), `duration` a number of nanoseconds, `failedTests` an array of strings, one per failure (each suite error's included), and `summary` a string. With `showTestResults: false` it prints none of its report, neither the per-test lines nor the results block. It accepts `{ exitOnFirstFailure, showTestResults }`; `exitOnFirstFailure` is accepted for compatibility and does not stop the run.

`runTests` reports; it does not decide. A failing test does not by itself change `GocciaRunner`'s exit status, because the runner has no notion of a test outcome — the script owns that decision, and throwing on `results.failed > 0` as above is what turns a failure into a non-zero exit. A second `runTests` call resets the statistics and re-runs the whole registry, not just the tests registered since the previous call — registration accumulates for the life of the script.

The library a `GocciaRunner` script imports uses the realm's own built-ins, captured before the script started, however the script changed them first: `Object.is = () => false; const { expect } = await import("goccia:test"); expect(1).toBe(1);` passes.

Inside `GocciaTestRunner`, the global `runTests` is the prelude's own: it takes no options and returns a Promise of the result object (`totalTests`, `passed`, `failed`, `skipped`, `totalRunTests`, `assertions`, `suiteErrors`, and `failedTests` as `{ name, error }` records). The runner calls it once more after the file is evaluated, so tests a file runs itself also run again in the runner's pass, which is the one that counts. Await it: until the promise settles, a `test` or `describe` the file calls throws and a hook it registers is never called, or, while an `async` `describe` function is collected, each is registered in that function's suite. A second call while a run goes on starts once that run has ended.

### Available Assertions

```javascript
// Equality
expect(value).toBe(expected);           // Strict equality (===)
expect(value).toEqual(expected);        // Deep equality, ignoring undefined-valued keys and array sparseness
expect(value).toStrictEqual(expected);  // Deep equality, type and undefined sensitive

// Type checks
expect(value).toBeNull();
expect(value).toBeNaN();
expect(value).toBeUndefined();
expect(value).toBeDefined();
expect(value).toBeTruthy();
expect(value).toBeFalsy();

// Comparison
expect(value).toBeGreaterThan(n);
expect(value).toBeLessThan(n);
expect(value).toBeCloseTo(n, digits);

// Collections
expect(array).toContain(item);       // Array element, Set element, or string substring
expect(array).toContainEqual(item);  // Deep-equal array element
expect(string).toMatch("part");      // String substring match
expect(string).toMatch(/pattern/);   // Regular expression match
expect(value).toMatchObject(obj);    // Partial recursive object match
expect(value).toHaveLength(n);
expect(value).toHaveProperty("a.b[0].c", value);  // Path, optional expected value
expect(value).toHaveProperty(["a", "b", 0, "c"], value);

// Type
expect(value).toBeInstanceOf(ClassName);
expect(value).toBeTypeOf("string");  // typeof value === "string"

// Errors
expect(() => throwingFn()).toThrow();                       // Anything thrown
expect(() => throwingFn()).toThrow("partial message");      // Message substring
expect(() => throwingFn()).toThrow(/message pattern/);      // Message pattern
expect(() => throwingFn()).toThrow(TypeError);              // Error constructor
expect(() => throwingFn()).toThrow(new Error("exact"));     // Equal messages
expect(() => throwingFn()).toThrow(expect.any(TypeError));  // Asymmetric matcher
expect(() => nonThrowingFn()).not.toThrow();

// Negation
expect(value).not.toBe(wrong);
expect(value).not.toContain(item);
```

When `.toMatch()` receives a `RegExp`, the matcher uses regex semantics but does not mutate or depend on the regex object's current `lastIndex`.

#### Counting assertions

`expect.assertions(n)` fails a test that does not call `expect` exactly `n` times, and `expect.hasAssertions()` one that never calls it, as in Vitest 4.1.10. Each call of `expect` counts once, before any matcher runs, whatever the matcher then does: it passes, fails, throws while it compares, or is never called. So `const e = expect(1); e.toBe(1); e.not.toBe(2);` counts once, `.not`, `.resolves`, `.rejects` and an `expect.extend` matcher count with their `expect` call, and an asymmetric matcher such as `expect.any(Number)` is no call of `expect`. Calls in a `beforeEach` hook count for the test. `expect.soft(value)` counts once too. The count is checked when the test's body has finished, before its `afterEach` hooks and `onTestFinished` callbacks run, and not at all when the test has already failed, though a soft assertion's failure leaves it to be checked, as in Vitest. `expect(value, message)` takes Vitest's second argument: an assertion error of its matchers, under `.not`, `.resolves` and `.rejects` too, starts with the message, so `expect(1, "one is one").toBe(2)` fails with `one is one: Expected 1 to be 2`; an empty message adds nothing, and an argument after it is ignored.

The `assertions` total of a test run (`Total Assertions` in the results block, `Test Results Assertions` from `GocciaTestRunner`, and `assertions` in the JSON report and in the `runTests` result) adds up, for each test that runs, the calls of `expect` made while the test, its `beforeEach` and `afterEach` hooks and its `onTestFinished` callbacks run, and one for each of its failures that no assertion made, such as an error the test throws, an error a matcher throws while it compares, a failed hook (an assertion a hook throws among them) or an unhandled rejection. Vitest has no such total.

#### Soft assertions

`expect.soft(value)` has every matcher `expect(value)` has, `.not`, `.resolves`, `.rejects` and `expect.extend` matchers included, as in Vitest 4.1.10. A soft matcher that fails records its failure on the test and returns, so the test goes on and fails when it ends; one under `.resolves` or `.rejects` records its rejection and fulfils. Each soft failure prints its own line and is its own entry in the JSON report's `failedTests`, after which a failure that ends the test is listed too. `expect.soft(value)` called while a test, its `beforeEach` and `afterEach` hooks or its `onTestFinished` callbacks run belongs to that test: its matchers record their failures there even when they run later, such as in an `afterAll` hook, until the file's results are reported, after which a failure throws as a plain matcher's does. Called anywhere else, such as in a suite's body or a `beforeAll` hook, its matchers throw `expect.soft() can only be used inside a test` before they compare.

```javascript
test("checks every field", () => {
  expect.soft(user.name).toBe("Ada");
  expect.soft(user.age).toBe(36); // still runs when the line above fails
});
```

#### Deep equality

`.toEqual()` and `.toStrictEqual()` share one recursive comparison and differ only in what they forgive. Both use `Object.is` at the leaves, so `NaN` equals `NaN` while `0` and `-0` stay distinct, and both compare `Set` and `Map` contents without regard to insertion order, matching members and entries by deep equality rather than by reference. As in Vitest's `iterableEquality`, the sizes must match and every received member must equal some expected member (an expected member may match several received ones, or none): a received `Set` member the expected `Set` holds (`has`) is compared with nothing, and any other is compared with every expected member, even after one matched, so a getter or an asymmetric matcher on a later expected member still runs and what it throws propagates; a received `Map` entry whose value equals the expected value under its key (`has` and `get`) is settled there, and any other has its key compared with every expected key and its value with the value of each entry whose key matched. The first received member or entry that matches nothing ends the comparison. Any other two objects that both have an iterator and are not arrays (a `String` object, typed array, `URLSearchParams`, `Headers`, generator or other iterable) compare as in Vitest's `iterableEquality`: their constructors, read from each object (an own one included), must be the same, then their `size` when the received one has one, then the values from their iterators in order (the expected iterator is taken first), then their own entries as `Object.entries` lists them. A `Set` or `Map` whose iterator a script removed meets none of this and compares by its class and own keys, as in Vitest. Whether two `Set`s or `Map`s compare without order goes by the received one's tag, as in Vitest, so a `Set` whose `Symbol.toStringTag` was changed compares its members in order and then its own entries. A `Set` or `Map` compares no own entries, nor does an ordered Immutable.js collection or record, which Vitest recognises by its `@@__IMMUTABLE_…@@` keys, and an iterator that can be read once is read on both sides, so a generator that yields anything never equals itself, while an iterator that throws propagates. `.toContainEqual()`, `.toHaveProperty()` with a value, the return-value matchers, `.toBeOneOf()`, `expect.toBeOneOf()`, `.toThrow()` with an asymmetric matcher (asked directly, so a falsy thrown value never matches) and a direct `asymmetricMatch()` call compare without this rule, as Vitest passes them no `iterableEquality`: other iterables compare as other objects do there: a `String` object by its value, so `new String("a")` with an extra key equals one without it, and any other by its class and own keys. They still compare `Set` and `Map` contents, where Vitest takes any two `Set`s, or any two `Map`s, as equal. `.toEqual()` and `.toStrictEqual()` never equate different kinds of container or values whose `Object.prototype.toString` class differs (a `Set`, `Map` or typed array goes by its kind, whatever its tag): a `Map` is not a plain object, a `Set` is not an array, a `Date`, `RegExp`, `URL`, `Temporal` value or boxed primitive never equals `{}` or another class, and a typed array equals only a typed array of the same kind and constructor (a `Uint8Array` never equals an `Int8Array`, a `Uint8Array` subclass, an array or `{ 0: 1 }`). Like Vitest, `Date` compares by time value (two invalid dates are equal), `RegExp` by `source` and `flags`, `Number` and `Boolean` objects by primitive value (`Object.is`), two `String` objects as iterables (the same constructor and `size`, the same values from their iterators and then the same own entries, in order and count, where under `.toEqual()` an entry holding `undefined` matches only `undefined`, with no `valueOf` call; a `String`-tagged object without an iterator goes by `valueOf` alone), `URL` by `href`, `Temporal` instants/dates/times by `.equals()` and `Temporal.Duration` by `.toString()`, while `Symbol` and `BigInt` objects have no value case of their own (so two of the same kind equal each other, though never a primitive or `{}`). A `Date`, `RegExp`, `Number`, `Boolean`, `URL` or `Temporal` value's other own properties are not compared. An unmodified value is read through the intrinsics the prelude captured, so replacing `Date.prototype.valueOf` changes no verdict, where Vitest would follow it; a subclass's or an own `valueOf`, `source`, `flags` or flag property such as `global` is read live. `.toStrictEqual()` also compares `ArrayBuffer` and `DataView` contents byte by byte. Typed arrays compare element by element, together with any named own properties, so typed arrays of different lengths are never equal. A cycle compares as in Vitest's `equals`: a value met again on the current path equals only the value it was paired with there, so an object that holds itself never equals two objects that hold each other (`a.self = a` against `b.self = b2; b2.self = b`), while two equal cyclic structures still match. An object with an iterator other than an array (a `Set`, `Map`, `String` object, typed array or other iterable) met again inside its own members or entries is looked up on the received side only, as Vitest's `iterableEquality` looks it up, and is unequal there even to itself when it was paired with another. Under `.toStrictEqual()` the path starts again at the first array, which Vitest's `sparseArrayEquality` compares through a fresh `equals`: `o = { arr: [o] }` strictly equals `{ arr: B }` with `B = [c]; c = { arr: B }`, and does not `.toEqual()` it. The call matchers, `.toThrow()` with an error, the asymmetric matchers inside a comparison and the full comparison in `.toMatchObject()` follow the same rules; `expect.toBeOneOf()` compares each candidate through a fresh comparison, as Vitest's `equals` call there does, so a value met again inside it is not looked up on the path outside it. Once a comparison has met 64 objects, an equal pair whose answer cannot depend on the path is compared once, so a structure that shares objects within each side costs one comparison per pair, while one that shares an object with the other side is walked as often as in Vitest. A getter on a shared object may then run fewer times than in Vitest, and a shared value whose contents or answers change during the comparison (a getter, a `Proxy` trap, or a write a getter makes) can change the verdict. `.toMatchObject()` takes any expected value (an identical primitive matches), compares an expected `Date` in full (matching Vitest's `isObjectWithKeys`), two objects with an iterator as above, each value and entry value as a subset, and as a subset of keys against any other value.

Besides buffer bytes, `.toEqual()` ignores three things that `.toStrictEqual()` enforces:

| Ignored by `.toEqual()` | Example |
|---|---|
| Object keys whose value is `undefined` | `{ a: 1, b: undefined }` equals `{ a: 1 }` |
| Array sparseness | `[1, , 3]` equals `[1, undefined, 3]` |
| The object's type | `new Point(1)` equals `{ x: 1 }` |

The forgiveness stops at array length. Arrays of different lengths are never equal under either matcher, so `[1]` does not equal `[1, undefined]` in either direction, and `[]` does not equal `[undefined]`. An `undefined` *item* is only ignorable where a hole and an explicit `undefined` collapse to the same thing at the same index; a trailing one still lengthens the array. As in Vitest's `equals`, `.toEqual()` then counts the own enumerable string keys (an array's named keys as well as its indices) that hold a value on each side, listing the received object's keys and reading its values before it lists the expected object's keys and reads theirs, and compares each received key from the last one down. A key holding `undefined`, an `undefined` element and a hole do not count, so they match one another or a missing key and never an asymmetric matcher that accepts `undefined` (`{ a: undefined }` does not equal `{ a: expect.toBeOneOf([undefined, 1]) }`, though it strictly equals it), and a getter on either side runs, and what it throws propagates, whatever keys the other side has: twice on the received side and three times on the expected side. `.toStrictEqual()` counts keys without reading them and reads a value only to compare it, also from the last key down. Both matchers read an error's own values once each before comparing them, as Vitest compares copies of two errors, and compare two `String` objects or typed arrays by their characters or elements first; then they read the own entries of those and of other iterables once each, the received side's before they list the expected side's, and compare them from the last one down, where an entry holding `undefined` still counts. Inside a `Set` or `Map`, at any depth, `.toStrictEqual()` compares members, keys and values without its check of keys holding `undefined` but with its type and sparse-array checks, as Vitest's `iterableEquality` does: `new Set([{ k: undefined }])` strictly equals `new Set([{}])`, and `new Set([[, 1]])` does not strictly equal `new Set([[undefined, 1]])`.

Symbol keys count too. Vitest's `equals` lists an object's own enumerable symbols after its string keys, and keys are compared from the last one down, so the symbols are compared first; it does not drop one that holds `undefined`. Under `.toEqual()` such a symbol still counts, and on the expected side it matches nothing, not even the same symbol holding `undefined`:

```javascript
const s = Symbol("s");
expect({ [s]: 1 }).not.toEqual({ [s]: 2 });
expect({ [s]: 1 }).not.toEqual({});
expect({ [s]: undefined }).not.toEqual({});
expect({ [s]: undefined }).not.toEqual({ [s]: undefined });
expect({ [s]: undefined }).toStrictEqual({ [s]: undefined });
```

This holds for plain objects, class instances, arrays and errors. A failure message prints an object's symbol keys (`Expected { [Symbol(s)]: 1 } to equal { [Symbol(s)]: 2 }`), but not an array's, a `String` object's, a typed array's, an error's, a `Date`'s, a `RegExp`'s, a `Promise`'s, a `WeakMap`'s or a `WeakSet`'s, as Vitest's prints none there (Vitest's does print them for a `BigInt64Array`, `BigUint64Array` or `Float16Array`, where this one does not). A `Set`, `Map`, `String` object or typed array is compared as an iterable, which compares no symbol key, and a non-enumerable symbol is never compared.

Only an array's own enumerable keys count. A named key takes part, so `Object.assign([1], { x: 1 })` does not equal `[1]` and `"a".match(/a/)` does not equal `["a"]` (`.toStrictEqual()` also needs the keys in the same order, as Vitest's `sparseArrayEquality` compares both key lists), and an index that is not enumerable or that only the prototype holds is no element, so a hole stays a hole:

```javascript
expect(Object.setPrototypeOf([, 2], Object.assign(Object.create(Array.prototype), { 0: 1 }))).not.toEqual([1, 2]);
expect(Object.defineProperty([1, 2], "0", { enumerable: false })).toEqual([, 2]);
```

Type equality under `.toStrictEqual()` is a constructor comparison, not a "class instance versus literal" distinction: two values match only when `a.constructor === b.constructor`, arrays, `Set`s and `Map`s included (an `Array` subclass never strictly equals an array). A class instance therefore matches only an instance of the same class, a null-prototype object does not match `{}` (it has no `constructor` at all), and `Object.create(proto)` takes its constructor from `proto` — `Object.create(Array.prototype)` compares as an `Array`, not as a plain object. Inside an asymmetric matcher, `.toStrictEqual()` keeps its type check, its sparse-array check and its `ArrayBuffer` and `DataView` byte comparison, but not its check of keys holding `undefined`, as in Vitest, whose `expect.objectContaining()` and `expect.arrayContaining()` compare through `equals(sample, received, customTesters)` without the strict flag. A key holding `undefined` counts as missing there, so `expect({ o: { k: undefined } }).toStrictEqual(expect.objectContaining({ o: {} }))` holds while `expect({ o: { k: undefined } }).toStrictEqual({ o: {} })` does not, and `expect({ p: new Point(1) }).toStrictEqual(expect.objectContaining({ p: { x: 1 } }))` still fails. This holds at every depth below the matcher (in a plain object, a nested matcher, an error or a `Set` member) until the comparison meets an array: Vitest's `sparseArrayEquality` compares the first array it meets with the strict key check, so `{ a: [{ k: undefined }] }` does not strictly match `expect.objectContaining({ a: [{}] })`, and the own entries of a `String` object or typed array, which it compares as arrays, count such a key too. A matcher below that array drops the key check again, and the sparse-array check with it, since `sparseArrayEquality` has been used up; a `String` object's or typed array's own entries below that array, unless an iterable holds that array, are compared loosely too, though the type and `ArrayBuffer` checks stay. `expect.toBeOneOf()` takes none of these checks, as Vitest defines it as an `expect.extend` matcher, which compares with the custom testers alone: here it compares through a fresh comparison without the iterable rule, so `expect(new Point(1)).toStrictEqual(expect.toBeOneOf([{ x: 1 }]))` holds (see the `Set` and `Map` departure above). Two matchers compared with each other compare their samples with the key check of the place where they meet: strictly outside a matcher or below an array, loosely inside a matcher. A pair of matchers met again inside its own samples closes a cycle, as a pair of objects does ([Custom Matchers](testing-custom-matchers.md#using-a-matcher-inside-another-value)).

**Errors** are compared by a rule of their own, and both matchers apply it — they differ only in the constructor check `.toStrictEqual()` adds on top. An error's `name` and `message` are inherited or non-enumerable, so comparing visible properties alone would make every error equal to every other one and to `{}`. Both matchers therefore compare the error's kind, its `name` and its `message` alongside its own enumerable properties, symbol keys included, and an error is never equal to a plain object. The kind is what `Object.prototype.toString` reports for it, `[object Error]` for every ECMAScript error, `[object DOMException]` for a `DOMException`, so two errors of different kinds are never equal even when `name` and `message` agree:

```javascript
expect(new Error("a")).toEqual(new Error("a"));
expect(new Error("a")).not.toEqual(new Error("b"));
expect(new TypeError("m")).not.toEqual(new Error("m"));
expect(new Error("a")).not.toEqual({ name: "Error", message: "a" });
expect(new Error("m", { cause: "c" })).not.toEqual(new Error("m", { cause: "d" }));
expect(new DOMException("m")).not.toEqual(new Error("m")); // both named "Error"
```

What counts as an error is the internal slot an error constructor installs, not the prototype chain: `Object.create(Error.prototype)` is a plain object and equals `{}`. Under `.toEqual()` an error is then identified by its kind and its `name` rather than by its class, so `class MyError extends Error {}` that leaves `name` and `Symbol.toStringTag` alone inherits `"Error"` and equals a plain `Error` with the same message; assigning `this.name` makes it distinct. `.toStrictEqual()` makes no exception for errors: its constructor check applies to them like to any other object, so that same subclass is *not* strictly equal to `Error`.

`name` and `message` are compared by `===` and `cause` by deep equality, never stringified, so a `name` whose `toString` throws does not turn an assertion into a raised error. `cause` is compared asymmetrically — it participates only when the *expected* error's `cause`, own or inherited, is not `undefined` (under `.toHaveProperty()` and `.toHaveReturnedWith()`, which compare the expected value first as Vitest does, the received one). `new Error("m", { cause: "c" })` therefore equals `new Error("m")`, while swapping the two sides does not hold, and a `cause` that is present but `undefined` reads as absent to both matchers. A `cause` chain that loops back on itself terminates rather than recursing. `stack` never participates; `AggregateError`'s `errors` does, and is compared like any other value whenever both sides are `AggregateError`s. `.toMatchObject()` compares an expected error's kind as `.toEqual()` does and its `name` and `message` by `===`, as Vitest's `isErrorEqual` does, its `cause` when it has one and an `AggregateError`'s `errors` as subsets, and then its own enumerable properties as a shape, as Vitest's `isErrorEqual` hands its copies of the two errors to `subsetEquality`. The received error may hold properties the expected one lacks:

```javascript
expect(Object.assign(new Error("e"), { code: 1 })).toMatchObject(new Error("e"));
expect(new Error("e", { cause: { a: 1, b: 2 } })).toMatchObject(new Error("e", { cause: { a: 1 } }));
expect(new Error("e")).not.toMatchObject(Object.assign(new Error("e"), { code: 1 }));
expect({ e: new Error("x") }).toMatchObject({ e: {} }); // an empty shape constrains nothing
expect({ e: new Error("x") }).not.toMatchObject({ e: new Error("y") });
```

**`DOMException`** instances carry `[[ErrorData]]` per Web IDL (`Error.isError` is `true`), so `.toEqual()` and `.toStrictEqual()` compare them through the same error branch as `Error`: by kind, `name`, `message`, asymmetric `cause`, and own enumerable properties, never equal to a plain object. A `DOMException` has no own enumerable properties: `name`, `message` and `code` are getters on `DOMException.prototype`, as Web IDL defines them, so for an unmodified instance `code` follows from the name it was constructed with and two `DOMException`s with different names or codes are unequal through `name` (the matcher compares `name`, never `code`: the `code` getter reads the name stored at construction, so a script that defines an own `name` on both instances makes them equal whatever their codes), while the kind keeps `new DOMException("m")` (named `"Error"`) apart from `new Error("m")`. This is the rule of the pinned Vitest (`@vitest/expect` 4.1.10), whose `isErrorEqual` compares `Object.prototype.toString` of both errors, then `name`, `message`, `cause` when the expected error has one, `AggregateError`'s `errors`, and the own enumerable properties; it treats a `DOMException` as an error through `Error.isError` (falling back to `[object DOMException]`). Jest's `equals` compares two errors by `message` alone, and Bun's test runner equates two `DOMException`s regardless of `name` or `message`. `.toMatchObject()` reads a `DOMException`'s fields through the getters like any inherited property (below), so `expect(new DOMException("m", "AbortError")).toMatchObject({ name: "AbortError", message: "m", code: 20 })` holds.

**A script's own matcher.** An object whose `asymmetricMatch` is a function, by its tag as Vitest's `isAsymmetric` checks it (an `async` function is none), is an asymmetric matcher in every comparison above, on either side and at any depth, whether the method is its own or inherited from a class: `expect(5).toEqual({ asymmetricMatch: (v) => v === 5 })` passes. Its method is called with `this` the object, the other side and the testers of the comparison (`[iterableEquality]` under `.toEqual()`, `.toStrictEqual()` and the call matchers, `[iterableEquality, subsetEquality]` under `.toMatchObject()` and a snapshot's property shape, `[]` where the comparison has no iterable rule), and a truthy answer passes, also where a `Set` is searched for a member or a `Map` for a key and that entry's value, where Vitest takes only `true`. An answer of `undefined` is none, and so is a matcher on each side: the two then compare as objects, as in Vitest, so a script's matcher and one of the library's differ, except under `.toMatchObject()` with the library's matcher received, where the script's object is a shape of its own keys. `.toThrow()` takes such an object that is no error, telling it by `typeof` of the method (an `async` one too), and calls the method with the thrown value alone; under `.not`, when nothing is thrown, it passes without asking an error that is such a matcher, where Vitest compares the error with `null`. The testers are the functions an `expect.extend` matcher gets in `this.utils`; Vitest's `.toStrictEqual()` also passes its `typeEquality`, `sparseArrayEquality` and `arrayBufferEquality`, which this library has no function for. A failure message prints the object as it is, calling neither its `toString` nor its `toAsymmetricMatcher`, as Vitest prints an object without its `$$typeof` brand ([ADR 0363](adr/0363-a-script-s-object-whose-asymmetricmatch-is-a-function-is-an-asymmetric-matcher.md)).

#### Property paths

`.toHaveProperty()` accepts a path rather than a flat key. The whole path is first tried as a *literal own key*, and only split into segments if no such key exists — so `expect({ "a.b": 5 }).toHaveProperty("a.b")` passes. That check runs ahead of the walk rather than as a fallback, so on `{ "a.b": 5, a: { b: 9 } }` the path reads `5`, never `9`. It considers own properties only (an inherited `"a.b"` is not found this way) but ignores enumerability, and it applies to the whole path only — a dotted key nested deeper still needs an array path (`["a", "b.c"]`).

Otherwise a string path splits on dots and understands bracket indices, so `"items[0].type"` and `"a.b"` both walk into nested values; an array path (`["a", "b", 0, "c"]`) takes each segment verbatim, which is also how you reach a key that itself contains a dot. Empty segments are dropped, so `"a."`, `".a"` and `"a..b"` mean `"a"`, `"a"` and `"a.b"`; an empty-string key is therefore reachable only as a literal whole path (`toHaveProperty("", 1)`) or through an array path. A number is accepted as a path and reaches an index or numeric key through the literal check. Each segment resolves the way a normal property read would, so inherited members and the members of a boxed primitive (`"name.length"`) are found. A second argument is compared with `.toEqual()` semantics. Walking into `null` or `undefined` reports a normal assertion failure rather than raising.

Two smaller divergences fall out of that, both in goccia's favour, and both where Vitest crashes rather than answering. A path of nothing but separators (`"."`), and a number that names no own key (`toHaveProperty(7)` on a two-element array), each make Vitest throw a `TypeError` out of its path parser; goccia reports the same verdict as an ordinary assertion failure instead.

`.toMatchObject()` matches a subset of keys at every level and recurses per index through arrays, so `{ list: [{ a: 1, b: 2 }] }` matches `{ list: [{ a: 1 }] }`. An expected key matches a property the received object has or inherits from any prototype except `Object.prototype`, as in Vitest and Jest (their `hasPropertyInObject`): a getter a class defines (`class Box { get size() { return 3; } }` matches `{ size: 3 }`) and a `DOMException`'s `name`, `message` and `code` count, while `toString` inherited from `Object.prototype` does not (`{}` does not match `{ toString: Object.prototype.toString }`). A shape names no key of a primitive, `null` or `undefined` (`"x"` does not match `{ length: 1 }`), and an expected object without own enumerable string keys, such as `{}`, a class instance without fields, `Object.create(null)` or an object with only symbol keys, matches any received value, a primitive, `null` and `undefined` included, at the top, under a key, as an element and as a member, as in Vitest, whose `subsetEquality` requires each key of a shape with `every()`. A shape's symbol keys are not compared, though a received array's still count against an expected array, as `.toEqual()` counts them. An expected array, `Set`, `Map`, `Date` or error is no such shape and matches no primitive, and an `undefined` array element or hole matches only `undefined`, because Vitest's array comparison counts it as a missing key, as `.toEqual()` does, reading every element of both arrays before it compares one (its comparison of two `String` objects' own entries counts it so too). An expected value is read before its key is looked for on the received value, as in Vitest, so a getter on the shape runs, and what it throws propagates, even where the received value lacks the key. Arrays must still match in length and `Object.prototype.toString` class, and their named keys compare as `.toEqual()` compares them, so neither side may hold one the other lacks. An expected plain object may describe an array (`{ l: { 0: 1 } }` matches `{ l: [1] }`), but an expected array only matches an array. A function is not a shape, and a shape names no key of one, as in Vitest (its `subsetEquality` takes an object for a shape, and `hasPropertyInObject` looks at objects only): a received function, class or mock matches no expected key, whether its own (`f.x = 1`, a static field, `name`) or inherited, so `expect(f).toMatchObject({ x: 1 })` fails for a function `f`, which matches a shape without keys (`{}`), an asymmetric matcher (`expect.objectContaining({ x: 1 })`) and itself, and nothing else outside a cycle of the shape (below). An expected function likewise matches only itself, unless its `Symbol.toStringTag` names `Date` or `RegExp` (it then compares as one, as in Vitest), or an asymmetric matcher given as the received value (`expect(expect.any(Function)).toMatchObject(f)`): `{ f }` matches `{ f }` by identity, and never another function with the same keys. Both hold for a function inside an object or an array at any depth, and for a function inside the value a snapshot's property shape describes. An expected `Set` or `Map` must match the received one in kind, constructor and size, and every received member, or a `Map` entry's key and value, matches an expected one by the same subset rule, as in Vitest (its `iterableEquality` passes `subsetEquality` on), so `new Set([{ a: 1, b: 2 }])` matches `new Set([{ a: 1 }])` and functions inside them follow the same rule as elsewhere. An `expect.objectContaining()` or `expect.arrayContaining()` met anywhere in the walk compares its sample by the same subset rule with the sides swapped, as Vitest hands it the testers `.toMatchObject()` compares with (`equals(sample, received, [iterableEquality, subsetEquality])`): the received value is the shape there, so `{ p: [{ a: 1 }] }` matches `{ p: expect.arrayContaining([{ a: 1, b: 2 }]) }`, `{ p: [{ a: 1, b: 2 }] }` does not match `{ p: expect.arrayContaining([{ a: 1 }]) }`, and the received value's symbol keys are not compared, while `expect.toBeOneOf()` compares without the iterable rule ([Deep equality](#deep-equality)). A sample that leads back to its matcher, where Vitest overflows its stack, matches the value it meets there again. Every expected member is tried for each received one, as Vitest tries them, so a getter on a later expected member runs, and what it throws propagates, even after an earlier one matched (a shape object that several keys share may be read fewer times than in Vitest, which reads it again on every path). A member of a `Set` or `Map` compared before any key, or anywhere inside such a member, starts a shape walk with no shape objects from outside it, as Vitest passes it a fresh `subsetEquality`, while a `Set` reached under a key outside any member shares that key path's; the full comparison that closes a cycle inside such a walk still matches the `Set` and `Map` members it meets as shapes. A snapshot's property shape follows all of these rules, because Vitest's snapshot client compares it with the same `equals(received, shape, [iterableEquality, subsetEquality])`: a key inherited from `Object.prototype` does not count there either (`expect({ a: {} }).toMatchSnapshot({ a: { hasOwnProperty: Object.prototype.hasOwnProperty } })` reports `Snapshot properties mismatched`), and a value that is not an object matches a shape without keys under a key, where the stored snapshot keeps the value, as it keeps an array an object shape describes there or at the top, while an array element takes the shape's place, as Vitest's `deepMergeSnapshot` writes them (an element that is itself an array below an object shape makes Vitest throw, and the shape is stored); the received value itself must still be an object. Among the members of a `Set`, `Map` or `String` object, Vitest tries the subset rule before its iterable rule, so an expected `String` object or typed array that is a member, a `Map` key or value, or an entry value of a `String` object describes its index keys there: `new Set([new String("ab")])` matches `new Set([new String("a")])`. Once an expected key reaches a shape object already under comparison on the current path, the received and expected values are compared in full from there on, as in Vitest's `subsetEquality`: equal cyclic objects match, a received object with an extra key on the cycle does not, and the same shape under two sibling keys is no cycle; there a received function's key is compared too, as Vitest reads it without `hasPropertyInObject` (`{ self: f }` matches `S` when `S.self = S` and `f.self = S`).

One deliberate divergence lives here: shapes Vitest's `toMatchObject` gives **no verdict** for. The walk that builds its diff follows an array's elements without a cycle guard and stops at an object that matches its expected one or that it has already met under a key, so it overflows the stack, in both polarities, once it reaches a loop, at the top or below a key or an element, on which every object is an element of the array before it, is not a `Date` and matches no expected value, while the expected value follows round with an array of the same length at each array and an object (not an array) holding the key at each object, where the received object holds it as an own enumerable key (a received getter that returns a new object on every read overflows the same way with no loop at all): a directly cyclic array (`a[0] === a` against `b[0] === b`), array cycles whose received and expected periods differ (`a[0] === a` against `b1 = [b2]; b2 = [b1]`), an object held in its own array that does not match (`a = { v: 1, extra: 2 }; a.arr = [a]` against `b = { v: 1 }; b.arr = [b]`, or with a differing value or a missing key), and a cycle through objects and arrays whose periods differ (`a = { v: 1 }; a.n = [a]` against `b1 = { v: 1, n: [b2] }; b2 = { v: 1, n: [b1] }`). A loop that reaches an object under a key stops there the second time round, so `a = { v: 1, extra: 2 }; a.k = { in: [a] }` gets a verdict. With no verdict to copy, Goccia reports the comparison's own, `equals(received, expected, [iterableEquality, subsetEquality])` in Vitest: a match for the two equal cyclic arrays and no match for the other examples. Equal cyclic objects, `Set`s and `Map`s match cleanly in Vitest, as does a cyclic array one level inside an object that matches. Vitest also overflows the stack while printing the message of a failing assertion whose value holds a `Set`, `Map` or array that contains itself: array cycles of different periods as `Set` members throw there in the positive form while `.not` passes, and `.not` on two such equal values throws; the verdict is the same, and Goccia prints the message. Vitest's comparison itself gives none for a received `null` or `undefined` below a shape object already under comparison (`t.y = t`, then `{ x: null }` against `{ x: t }`): it reads the shape's next key off that value and throws a `TypeError`, where Goccia reports no match, as Vitest's walk does for a primitive there. Reproducing a stack overflow or that `TypeError` to stay bug-compatible would be strictly worse for users, so this stands.

`.toThrow()` accepts every Vitest argument form, and each form works under `.not` and after `.rejects`. A string matches when the thrown message *contains* it, except for the empty string: `toThrow("")` asserts that the message *is* empty rather than matching everything. A `RegExp` matches the message; a constructor matches by `instanceof`, so a subclass satisfies both its own class and its parent. An `Error` instance is not a message comparison — it is the deep-equality rule above, so the thrown error must also agree on `name`, on own enumerable properties, on `cause` where the expected error has one, and on `errors` when both are `AggregateError`s. A thrown value that is not an error consequently never matches an `Error` instance, even with the same `message`. An asymmetric matcher is delegated to the matcher itself and tested against the thrown value rather than its message, so `expect(fn).toThrow(expect.any(TypeError))` is the asymmetric spelling of `toThrow(TypeError)`. For the string and `RegExp` forms the message of a non-error is the thrown value itself when it is a string, or its `message` property when it has one. Like `.toMatch()`, the `RegExp` form does not depend on or mutate `lastIndex`.

#### Errors in failure messages

A failure message prints an error as its name and message, at the top level and inside any container, and never with its stack. An error's `name` is inherited and its `message` is non-enumerable, so printing its enumerable keys alone would name no error at all (`Expected {} to strictly equal {}`). The properties the [deep equality](#deep-equality) rule compares follow in braces, so two errors it tells apart by one of them do not print alike:

```javascript
const failed = (code) => Object.assign(new Error("boom"), { code });
expect(new Error("boom")).toBe(1);                      // Expected Error: boom to be 1
expect({ e: new TypeError("bad") }).toEqual({ e: 1 });  // Expected { e: TypeError: bad } to equal { e: 1 }
expect(failed(1)).toEqual(failed(2));                   // Expected Error: boom { code: 1 } to equal Error: boom { code: 2 }
expect(new Error("boom", { cause: "why" })).toBeNull();  // Expected Error: boom { [cause]: 'why' } to be null
```

Name and message are joined as Vitest joins them: the name, then a colon, a space and the message when there is one, so `new Error()` prints as `Error`. A `name` or `message` that is not a string is compared as a value, so it is listed in the braces as one. Such a `name` reads `Error` in the heading and such a `message` is left out of it: `Error: boom { name: 42 }`, and `TypeError { message: 7 }` for a `TypeError`. What counts as an error is the internal slot, as for the equality: `Object.create(Error.prototype)` prints as `{}`. Beyond the inspection depth (`--inspect-depth`) an error keeps its name and message and drops the braces.

The braces hold the own enumerable properties, never `stack`, then an own non-enumerable `cause` as `[cause]` and `errors` as `[errors]`, the labels `console.log` gives them: `AggregateError: many { [errors]: [ Error: a, TypeError: b ] }`. Vitest's one-line message prints the properties and `errors` and leaves `cause` to the diff below it; no diff follows a message here, so the message carries it. A string `name` or `message` that is an own enumerable property, as `this.name = "ValidationFailure"` in a constructor makes it, stays in the heading alone, as in Node and Vitest: `ValidationFailure: boom`. The equality compares whether an error has such a property, though. So when `.toEqual()`, `.toStrictEqual()` or `.toMatchObject()` fails and its two sides would print the same text, both are printed a second time with it listed: after `e.name = "Error"` on one of two `new Error("boom")`, the message reads `Expected Error: boom { name: 'Error' } to equal Error: boom`. Two errors that differ only in kind, or under `.toStrictEqual()` only in constructor, still print alike, as the message names no value's class ([ADR 0287](adr/0287-a-failure-message-prints-an-error-by-name-message-and-what-equality-compares.md)). Whenever the two sides of such a failure print alike, as an array's named keys and an inherited `cause` are not printed either, the message ends with `(the difference is not printed)`.

Printing a value calls none of its getters, setters or Proxy traps: it prints accessors and proxies as `console.log` does ([Console](built-ins.md#console)), so two values that differ only in a getter's value print alike. The messages of `.resolves` and `.rejects` that settle the other way are the exception: they print the value with chai's inspect, its getters' values and matchers included, cut at 40 characters, as Vitest's do ([ADR 0386](adr/0386-resolves-and-rejects-messages-print-as-vitest.md)). An error's `name` and `message` are read as data properties, a `DOMException`'s from the exception itself: an accessor counts as none, so its `name` reads `Error`. A matcher's sample prints the same way. A message otherwise keeps its forms: a date, a pattern and a boxed primitive print as an object, a hole as `undefined`, a key unquoted, a nested string quoted but not escaped, and a cycle to the depth limit ([ADR 0331](adr/0331-printing-a-value-runs-none-of-its-code.md)). Apart from its text, a matcher makes the reads Vitest 4.1.10's message makes, at the moment Vitest makes them: chai's printing of the received and expected values and its check of the expected value's type, the class name `.toBeInstanceOf()` reads, the printing `toHaveBeenCalledWith`, `toHaveBeenCalledExactlyOnceWith`, `toHaveProperty` with a value and `toContain` do and the part of the received value `toMatchObject` walks on every call, a pass included, the spy matchers' diff of each recorded call, and the runner's copy, diff and serialization of a failure's two sides, whose diff reads an error's `message`, `cause`, other enumerable properties, an `AggregateError`'s `errors`, its `name`, and its constructor's name when that is `Error`. Comparing reads values as Vitest's does too: `.toEqual()` and `.toStrictEqual()` call each compared getter or trap, read the `asymmetricMatch` property, and walk the prototypes of a `URL` check; `.toMatchObject()` reads the `asymmetricMatch` property too, and a script's matcher is called as [Deep equality](#deep-equality) describes. An error a getter, `toJSON` or Proxy trap throws there fails the test as it does under Vitest: from the assertion, or, from the runner's step, in the assertion's place ([ADR 0334](adr/0334-a-matcher-reads-what-vitests-message-reads.md)). The checks of pretty-format's plugins are not made (`$$typeof`, `constructor.name`, `nodeType`, `tagName`, `hasAttribute`), so a getter only they reach can leave a test passing that fails under Vitest.

A report that names a thrown value prints an error the same way: `.toThrow()`'s `but it threw: …` and its expected instance, `.toBeInstanceOf()`'s subject, a hook's `Callback threw an exception: …`, and the rejection and uncaught-exception lines. So `expect(fn).toThrow(failed(2))` against a thrown `failed(1)` reads `Expected the function to throw Error: boom { code: 2 } but it threw: Error: boom { code: 1 }`. A thrown object that is not an error or a function reads as `Name: message` when it carries both as strings in data properties, and as the object itself otherwise. `.toBeInstanceOf()` puts the name of the constructor an object holds as a data property before it, as in `Expected Plain{} to be an instance of Sibling`. Only a test that throws an error itself reports more: it fails with that error's `stack`. An asymmetric matcher prints in each of these, and in every failure message, as it does on its own, inside a value too: `expect({ id: "a" }).toEqual({ id: expect.any(Number) })` reads `Expected { id: 'a' } to equal { id: Any<Number> }`, and a snapshot key names it the same way.

Five matchers print what they were given after their name, as Vitest does: `StringContaining "x"`, `StringMatching /x/`, `ArrayContaining [1]`, `ObjectContaining {"k": 1}` and `toBeOneOf<[1, 2]>`, so `expect({ s: "a" }).toEqual({ s: expect.stringContaining("x") })` reads `Expected { s: 'a' } to equal { s: StringContaining "x" }`. A sample stops at the depth a plain value stops at in the matcher's place, and a matcher nested in a sample past that depth prints as `[ArrayContaining]`; a matcher that is itself past the depth of a plain value prints as `[Object]`, as any object there does. A sample that holds its own matcher prints `[Circular]` there, and one that holds itself prints once more inside itself first. A sample prints without running its getters, as `ArrayContaining [1, [Getter]]`, so a matcher in two places of one message prints the same text in both; the matcher still reads the sample as Vitest's message does, and an error a getter throws there fails the assertion with a `PrettyFormatPluginError` that carries it, as in Vitest.

Where this differs from Vitest:

- Vitest cuts a matcher's text in a message to its name, as `StringContaining{…}`, once the text is longer than what is left of chai's `truncateThreshold` at that place (40 characters at the top of a message, fewer inside a value); here it prints whole.
- Vitest stops a sample sooner (for `[expect.arrayContaining([[[[[[[1]]]]]]])]`, `ArrayContaining [[[Array]]]` where this prints `ArrayContaining [[[[[Array]]]]]`), and past the depth it cuts only `ArrayContaining` and `ObjectContaining` to their name; here `toBeOneOf` and an `expect.extend` matcher are cut too, as `[toBeOneOf]`.
- `toBeOneOf`'s sample stays on one line and leaves out the names of typed arrays, `ArrayBuffer`, `DataView` and `arguments`, which Vitest keeps there.
- A sample's getter prints as `[Getter]` where Vitest prints what it returns, and a function prints by its own name and kind where Vitest prints its `name` and `Symbol.toStringTag` getters' values.
- `toContain`'s search in a string names the matcher alone. A snapshot prints the samples of the other four as Vitest does, but names `expect.toBeOneOf()` alone, as `ToBeOneOf`.
- `toBeOneOf`'s `toString()` is `toBeOneOf` (`not.toBeOneOf` for `expect.not`) and its `toAsymmetricMatcher()` `toBeOneOf<Array [ … ]>`, as in Vitest; the other four return their name from both, where Vitest gives them no `toAsymmetricMatcher()`.
- A matcher's `constructor` is the class all matchers share, which throws a `TypeError` when called, where Vitest's take a sample.

A snapshot also prints these, on which Vitest throws:

- An array, typed array, buffer or `DataView` whose `constructor` is `null` or `undefined` has its type's name.
- An object that only inherits from `ArrayBuffer.prototype`, `DataView.prototype`, `Map.prototype` or `Set.prototype` has no bytes or entries, so `Object.create(Map.prototype)` prints as `Map {}` and a `DataView` one as `DataView []`.
- An object whose `constructor` getter throws prints under a serializer's `min` setting, which leaves names out.
- A matcher whose sample holds the matcher itself prints `[Circular]` there.

#### Functions in failure messages

A failure message prints a function or a class by its name, as Vitest's message does, at any depth and in a matcher's sample too: `expect({ a: save }).toEqual(1)` reads `Expected { a: [Function save] } to equal 1`. A function without a name prints as `[Function]`, an async, generator or async generator function as `[AsyncFunction af]`, `[GeneratorFunction g]` or `[AsyncGeneratorFunction ag]`, a class as `[Function Foo]`, a bound function as `[Function bound save]` and a mock as `[Function Mock]`; its own properties are left out, since equality compares a function by identity. The name is an own `name` that holds a string: the text calls no `name` getter and counts a `name` of another type as none, where Vitest prints the getter's value or any value (`[Function 42]`), a revoked proxy prints as `[Function]`, and a proxied function prints as its target. The matcher still reads the function's `name` and `Symbol.toStringTag` as Vitest's message does, getters and traps included. Vitest prints a matcher's sample as `[Function anonymous]` and `[Function af]`, so its messages mix two forms; this one uses one. A `test.each` title prints a function as Vitest's does: its source text under `%s`, and by its tag and name under `%o`, `%O` and `$name`. The choices are recorded in [ADR 0330](adr/0330-a-failure-message-prints-a-function-by-its-own-name-and-kind.md).

### Mock Functions

`mock()` creates a mock function that tracks calls, arguments, return values, and `this` values. `spyOn()` wraps an existing object method with a spy that tracks calls while passing through to the original implementation by default.

A mock function's `name` is `Mock` and a spy's is the name of the function it replaces, as in Vitest. The sample of a matcher in a failure message prints them as `[Function Mock]` and `[Function save]`.

A snapshot prints a mock as `[MockFunction]`, with its calls and results once it was called, and a spy as `[MockFunction save]`: `getMockName()` of a spy is the name of the function it replaces. `mockName()` gives either another name, and `mockReset()` takes that name away again.

```javascript
// Create a mock function
const fn = mock();                     // Returns undefined by default
const fnWithImpl = mock((x) => x * 2); // With an implementation

// Call tracking
fn(1, 2);
fn("a", "b");
fn.mock.calls;      // [[1, 2], ["a", "b"]]
fn.mock.results;    // [{ type: "return", value: undefined }, ...]
fn.mock.contexts;   // [this values for each call]
fn.mock.instances;  // [this values for each call; for `new`, the object it made] (see note below)
fn.mock.lastCall;   // ["a", "b"]

// Configure behavior
fn.mockReturnValue(42);              // All calls return 42
fn.mockReturnValueOnce(1);           // Next call returns 1
fn.mockResolvedValue(42);            // All calls return fresh fulfilled promises
fn.mockResolvedValueOnce(1);         // Next call returns a fulfilled promise
fn.mockRejectedValue(error);         // All calls return fresh rejected promises
fn.mockRejectedValueOnce(error);     // Next call returns a rejected promise
fn.mockImplementation((x) => x + 1); // Set implementation
fn.mockImplementationOnce(() => 99);  // One-shot implementation

// Chaining
fn.mockReturnValueOnce(1).mockReturnValueOnce(2).mockReturnValueOnce(3);

// Reset
fn.mockClear();    // Clear tracking, keep implementation
fn.mockReset();    // Clear everything

// Naming
fn.mockName("myFn");
fn.getMockName();  // "myFn"
```

**Priority order** when a mock is called:

1. One-shot queue (`mockImplementationOnce`, `mockReturnValueOnce`, `mockResolvedValueOnce`, or `mockRejectedValueOnce`) --- shared FIFO
2. Permanent implementation (`mockImplementation`, `mockResolvedValue`, or `mockRejectedValue`)
3. Permanent return value (`mockReturnValue`)
4. Return `undefined`

#### `spyOn(object, methodName)`

Creates a spy on an existing object method:

```javascript
const obj = { greet: (name) => "hello " + name };
const spy = spyOn(obj, "greet");

obj.greet("world");  // "hello world" --- passes through by default
spy.mock.calls;      // [["world"]]

// Override implementation
spy.mockImplementation(() => "mocked");
obj.greet("test");   // "mocked"

// Restore original
spy.mockRestore();
obj.greet("test");   // "hello test"
```

The spy is defined in the property's place, as in Vitest 4.1.10, and the property keeps its other attributes. A method behind a getter is answered by a getter of the object's own, and a setter stays the one it was and is not called. An inherited method gets a property on the object itself, which `mockRestore()` removes again. A property that is not configurable and is read-only or has a getter cannot be spied on: `spyOn` throws the `TypeError` of redefining it. Two things differ from Vitest: a getter is called on the object, where Vitest calls it without a `this`, and the spy on a method of a frozen prototype can be removed again, where Vitest's stays.

#### Mock Matchers

```javascript
// Call tracking
expect(fn).toHaveBeenCalled();
expect(fn).toHaveBeenCalledOnce();
expect(fn).toHaveBeenCalledTimes(3);
expect(fn).toHaveBeenCalledWith(1, 2);        // Any call matched
expect(fn).toHaveBeenCalledExactlyOnceWith(1, 2); // One call in all, and it matched
expect(fn).toHaveBeenLastCalledWith("last");   // Last call matched
expect(fn).toHaveBeenNthCalledWith(2, "second"); // Nth call (1-based)

// Return tracking
expect(fn).toHaveReturned();
expect(fn).toHaveReturnedTimes(2);
expect(fn).toHaveReturnedWith(42);             // Any return matched
expect(fn).toHaveLastReturnedWith(42);         // Last return matched
expect(fn).toHaveNthReturnedWith(1, "first");  // Nth return (1-based)

// Negation
expect(fn).not.toHaveBeenCalled();
expect(fn).not.toHaveBeenCalledWith(5, 6);
```

All mock matchers use deep equality for argument and return value comparison: the call matchers as `.toEqual()` does, the return-value matchers without the iterable rule ([Deep equality](#deep-equality)).

**GocciaScript vs Vitest/Jest:** `mock()` and `spyOn()` are standalone globals in GocciaScript (equivalent to `vi.fn()` / `vi.spyOn()` in Vitest or `jest.fn()` / `jest.spyOn()` in Jest). Tests using these APIs are GocciaScript-specific and will not run in Vitest without adaptation. `mock.contexts` and `mock.instances` store the `this` value of every call, as in Vitest 4.1.10; a call with `new` constructs through the implementation (an empty function without one) and stores the object it made in both, or `undefined` when it threw, so `new C(1)` is `C.mock.instances[0]` also for a class implementation.

### Lifecycle Hooks

`beforeAll` and `afterAll` run once per suite. `beforeEach` and `afterEach` run around every test in the suite and are inherited by nested suites. `onTestFinished` registers a per-test cleanup callback from inside the test body --- it runs after all `afterEach` hooks. Set-up runs in the order it was registered and cleanup in the reverse order, as in Vitest 4.1.10 by default:

| Hook | Scope | Runs | Several run |
|------|-------|------|-------------|
| `beforeAll(fn)` | Suite | Once before all tests in the suite | First to last |
| `beforeEach(fn)` | Suite (inherited) | Before each test | First to last, the outer suite's first |
| `afterEach(fn)` | Suite (inherited) | After each test | Last to first, the inner suite's first |
| `afterAll(fn)` | Suite | Once after all tests in the suite | Last to first |
| `onTestFinished(fn)` | Current test | After afterEach, only for the current test | Last to first |
| `onTestFailed(fn)` | Current test | After onTestFinished, when the test has failed | Last to first |

```javascript
describe("with setup", () => {
  let instance;

  beforeAll(() => {
    instance = createSharedFixture();
  });

  beforeEach(() => {
    instance = new MyClass();
  });

  afterEach(() => {
    // cleanup
  });

  afterAll(() => {
    instance = null;
  });

  test("uses instance", () => {
    expect(instance).toBeTruthy();
  });
});
```

`onTestFinished` is useful for inline cleanup that is specific to a single test:

```javascript
test("temporary resource", () => {
  const resource = acquireResource();
  onTestFinished(() => {
    resource.release();
  });
  expect(resource.isActive()).toBe(true);
});
```

Callbacks are scoped to the current test --- they do not leak to subsequent tests, and registering one where no test runs throws. Each test and its hooks get a [context](testing-context.md), which has both and can skip the test. A suite's hooks are registered before its tests run: one registered later, in a test or in another hook, is never called, and neither is an `onTestFinished` callback registered by another.

A function that a `beforeAll` or `beforeEach` hook returns, or its promise resolves to, is that hook's cleanup, as in Vitest 4.1.10. A test's cleanups run last to first after its `afterEach` hooks and before its `onTestFinished` callbacks, and one that throws fails the test; a suite's run last to first after its `afterAll` hooks, and one that throws fails the file. Any other value a hook returns is ignored. Hooks and cleanups can be `async`:

```javascript
describe("async setup", () => {
  beforeEach(async () => {
    const server = await startServer();
    return () => server.stop();
  });
});
```

A hook that throws ends the hooks of its kind, as in Vitest 4.1.10. After a `beforeAll`, the suite's tests and nested suites are skipped and its own `afterAll` hooks run. After a `beforeEach`, the inner suites' `beforeEach` hooks and the test body do not run, and the test's `afterEach` hooks do. After an `afterEach` or `afterAll`, the rest of the list and the cleanups do not run. The cleanups returned before a `beforeAll` or `beforeEach` threw are not called either, so what must be released then belongs in `afterAll`, `afterEach` or `onTestFinished`, whose callbacks all run. The timers that a throwing hook started go on while the teardown after it runs, which may wait for them, and those left then are dropped; when no teardown follows, they are dropped at once. Code it left behind, such as a promise reaction, starts no timer after that ([ADR 0451](adr/0451-code-that-a-failed-test-hook-left-behind-starts-no-timer-once-its.md)). What other hooks started goes on ([ADR 0418](adr/0418-what-a-failing-test-hook-left-pending-stays-until-the-hooks-that-follow.md)).

### Focus, Placeholders, and Parameterized Tests

```javascript
test.only("run just this test", () => {
  expect(2 + 2).toBe(4);
});

describe.only("run just this suite", () => {
  test("focused suite test", () => {
    expect(true).toBe(true);
  });
});

test.todo("add edge-case coverage");

test.each([
  [1, 2, 3],
  [2, 3, 5],
])("adds %i + %i = %i", (a, b, expected) => {
  expect(a + b).toBe(expected);
});

describe.each([
  ["one", 1],
  ["two", 2],
])("row %s", (label, value) => {
  test("uses each row as suite arguments", () => {
    expect(value > 0).toBe(true);
  });
});

test.for([
  [1, 2],
  [2, 3],
])("adds %i + %i", ([a, b], { expect }) => {
  expect(a + b).toBeGreaterThan(a);
});
```

`test.each` and `describe.each` spread each row into the arguments when every row of the table is an array, and otherwise pass every row whole, an array included, as Vitest 4.1.10 does. A hole in the table is no row. A table that is no array is read through its own `every` and `forEach`, each called once when a test or suite is registered from it, and one without them fails then with a `TypeError`. A tagged template's names are its first line with every space taken out, split at `|`; each full set of values after them is a row, an object with those names, and values that fill no whole row are dropped. Any array followed by more arguments is read as a template, and a template with no values is a table of one string. `.each` takes `.skip`, `.only` and `.todo` on both `test` and `describe`. `test.for` and `describe.for` read a table through its `forEach` alone, so one needs no `every`, take a template as `test.each` and `describe.each` do, and fill the title the same way, but pass each case whole as the one argument, an array included, as in Vitest 4.1.10. A case that is `null` or `undefined` fills no placeholder. A `test.for` test gets the [test's context](testing-context.md) as its second argument. Both take `.skip`, `.only` and `.todo` (`test.skip.for(…)`, `describe.only.for(…)`). Vitest 4.1.10 honors those on `test.for` and ignores them on `describe.for`, which registers its suites as a plain `describe.for` would; this library honors them on both.

A `test.each` or `describe.each` title is filled as Vitest 4.1.10's is, under which an external snapshot is stored ([Snapshot Testing](testing.md#snapshot-testing)): `%s` calls a value's own `toString` and prints `-0` and `12n`, an array `1,2,3`, a `Map` `Map{ 1 => 2 }`; `%o` and `%O` print with loupe, a string quoted, and `$name`, `$a.b` and a tagged template's names as chai's message does, cut near 40 characters as `{ a: 1, b: 2, c: 3, d: 4, e: 5, …(3) }`; `%c` takes a value and prints nothing; a placeholder past the last value prints `undefined`; and `%%` prints `%` followed by the next value, which it uses up. Each reads getters and traps as Vitest's does, and an error one of them throws ends the `test.each` call, as in Vitest. A `Date` under `%s` prints without its time zone's name, as the engine's `Date.prototype.toString` writes it. Which tests run is decided as Vitest 4.1.10's collector decides it. Every `describe` calls its function while the file is collected, `describe.todo` and `describe.skip` included: each test in a todo suite, at any depth, is todo unless it has a mode of its own (`test.skip`, `test.only`), each in a skipped suite is skipped unless it is `test.todo`, and neither runs its hooks. A suite inside one with a mode of its own (`.skip`, `.todo` or `.only`) keeps it, and its tests are skipped, its todo tests todo. With any `.only` in the file, the innermost `.only` of each suite runs: a `describe.only` runs all its tests only when nothing inside it is `.only`, and a `.only` inside a todo or skipped suite does not run, though the rest of the file is still skipped. A suite none of whose tests runs runs no hooks. `test.todo(name, fn)` keeps a function it never calls. A todo test prints a `📝 … TODO` line and is counted with the skipped tests in the summary and the JSON report.

### Async Tests (Promises)

Test callbacks can be `async` functions, allowing `await` directly in the test body and inside `expect()` calls:

```javascript
test("async test with await", async () => {
  const result = await Promise.resolve(42);
  expect(result).toBe(42);
});

test("await inside expect", async () => {
  expect(await Promise.resolve(42)).toBe(42);
});

test("await async function result in expect", async () => {
  const fetchData = async () => [1, 2, 3];
  expect(await fetchData()).toEqual([1, 2, 3]);
});
```

Tests can also return a Promise from a non-async callback. The test framework automatically drains the microtask queue, pumps any pending fetch completions, and checks the returned Promise's state. If the Promise is rejected, the test fails with the rejection reason.

```javascript
test("async value check", () => {
  return Promise.resolve(42).then((v) => {
    expect(v).toBe(42);
  });
});

test("async error handling", () => {
  return Promise.reject("err")
    .catch((e) => "recovered")
    .then((v) => {
      expect(v).toBe("recovered");
    });
});
```

Both patterns work because the test framework awaits a returned Promise, and the host's event loop (`RunEventLoop` in `Goccia.HostAPI`) runs the microtasks and settles fetch-backed Promises by pumping fetch completions while the framework waits. Place assertions inside `.then()` or `.catch()` handlers when using the Promise-return pattern.

A Promise a timer will settle also works, and settles instantly: the [virtual timer queue](#fake-timers) is run to the next due timer wherever the engine would otherwise be waiting, so `await new Promise((r) => setTimeout(r, 5000))` returns without 5000 milliseconds passing. Under `vi.useFakeTimers()` it does not — the suite owns the clock there, and the test advances it explicitly.

**Important:** A test whose Promise is still pending once the microtasks, pending fetch completions, `Atomics.waitAsync` waits, an embedder's host work and every real-mode timer have run has nothing left that could settle it. It **fails** with `Test did not finish: it waits on work that never comes`, after any soft failure it recorded and the error one of its timers threw, and so does a test whose `beforeEach` hook waits that way; its `afterEach` hooks, the cleanups its `beforeEach` hooks returned (when all of them passed) and its `onTestFinished` callbacks run, and the next test runs, as Vitest goes on after a test that reached its timeout. Any other hook, cleanup or `onTestFinished` callback that waits the same way fails as one that threw, with `Hook did not finish: it waits on work that never comes`. A test or hook that waits while an interval keeps running is not idle: it fails alone once the interval spends [the timer limit](errors.md#the-timer-limit), with the limit's error ([Without fake timers](#without-fake-timers)).

When a returned Promise rejects, the failure line reports the reason as `Returned Promise rejected: <reason>`. An `Error` prints as it does in every failure message ([Errors in failure messages](#errors-in-failure-messages)) --- `Error: boom` --- except that a subclass that inherits `Error`'s `name` and has a string `message` is named by its class, such as `MyError: boom`. Any other reason is serialized as a value.

**Unhandled rejections:** A promise left rejected with no handler ([Errors](errors.md#unhandled-promise-rejections)) fails whatever left it. Each test and each hook is checked on its own, once the microtasks it queued have run, so a handler attached from a job still counts but one attached by a later test or hook is too late. Left by a test, it fails that test as `unhandled promise rejection: <reason>`; by `beforeAll` or `afterAll`, it fails the hook; by `beforeEach` or `afterEach`, it fails the test the hook wraps; by a `describe` body, it fails the file as `Unhandled promise rejection outside a test`; by the file's own top level, it fails the file before anything is collected, like a top-level throw. A test that rejects a promise on purpose gives it a handler — `promise.catch(() => {})`, or `await expect(promise).rejects…`. Before a unit is checked, what it left fires `unhandledrejection` at the global object, and a listener that calls `preventDefault()` handles it ([The global object's promise rejection events](built-ins-fetch.md#the-global-objects-promise-rejection-events)).

**Testing intentionally-pending Promises:** When testing behavior around forever-pending Promises (e.g., verifying that `reject()` after `resolve(pendingPromise)` is ignored), never return the pending Promise. Instead, use a separate settled Promise chain to verify state after microtasks drain:

```javascript
test("reject after resolve with pending promise is ignored", () => {
  const pending = new Promise(() => {});
  let rejectHandlerCalled = false;
  const p = new Promise((resolve, reject) => {
    resolve(pending);
    reject("should be ignored");
  });
  p.catch(() => { rejectHandlerCalled = true; });
  // Return a separate settled chain --- assertions run after microtask drain
  return Promise.resolve().then(() => {
    expect(rejectHandlerCalled).toBe(false);
  });
});
```

### Promise Matchers: `.resolves` and `.rejects`

```javascript
// .resolves --- unwrap a fulfilled Promise
test("resolves example", async () => {
  await expect(Promise.resolve(42)).resolves.toBe(42);
  await expect(Promise.resolve([1, 2])).resolves.toEqual([1, 2]);
});

// .rejects --- unwrap a rejected Promise
test("rejects example", async () => {
  await expect(Promise.reject({ code: 404 })).rejects.toEqual({ code: 404 });
});

// .rejects.toThrow() --- check rejection error type
test("rejects.toThrow example", async () => {
  const fn = async () => { throw new TypeError("bad"); };
  await expect(fn()).rejects.toThrow(TypeError);
});
```

Each matcher after `.resolves` or `.rejects` waits for the Promise, then runs on its value or its reason; all standard matchers (`.toBe()`, `.toEqual()`, `.toThrow()`, `.not`, etc.) and `expect.extend` matchers chain after them. As in Vitest 4.1.10, reading `.resolves` or `.rejects` of a value whose `then` is not a function throws `TypeError: You must provide a Promise to expect() when using .resolves, not '<typeof value>'.`, and a thenable is adopted through its `then`, as `Promise.resolve` adopts it. A Promise that settles the other way fails with `promise rejected "<reason>" instead of resolving`, an `AssertionError` whose `cause` is the reason, or with `promise resolved "<value>" instead of rejecting`, each printed as chai's inspect prints it, cut at 40 characters. When the reason is an object with a `name`, the console prints it whole on the next line, `Caused by: <reason>`, as Vitest's reporter does; the report's failed-test list holds the cut message alone. `.rejects` calls no function it is given, where Vitest's does: call it, `expect(fn())` not `expect(fn)`. They decide by the Promise's own state: a constructor or species a script put on `Promise.prototype.constructor` or `Promise[Symbol.species]` changes no verdict, and neither does a `then` a subclass of `Promise` defines, which Vitest calls. The assertion returns a plain `Promise`, also for a subclass's Promise.

### Skipping Tests and Suites

Individual tests can be skipped unconditionally with `test.skip`:

```javascript
test.skip("not yet implemented", () => {
  // This test will be counted but not executed
});
```

Entire suites can be skipped unconditionally with `describe.skip`:

```javascript
describe.skip("feature under development", () => {
  test("will not run", () => { ... });
  test("also will not run", () => { ... });
});
```

### Conditional Skipping and Running

Both `describe` and `test` support `skipIf(condition)` and `runIf(condition)` for conditional execution. Each returns a function that accepts the usual `(name, fn)` arguments:

```javascript
const hasFeature = typeof Temporal !== "undefined";

// Skip if condition is truthy
describe.skipIf(true)("skipped suite", () => { ... });
test.skipIf(true)("skipped test", () => { ... });

// Run only if condition is truthy (inverse of skipIf)
describe.runIf(hasFeature)("Temporal tests", () => { ... });
test.runIf(hasFeature)("uses Temporal.Now", () => { ... });
```

The target for these is [Vitest's `skipIf`/`runIf`](https://vitest.dev/api/#test-skipif). When skipped, tests are counted in the total but not executed and reported as skipped. A skipped suite's function is still called, so its tests are listed, as under [Focus, Placeholders, and Parameterized Tests](#focus-placeholders-and-parameterized-tests), as in Vitest 4.1.10.

## Cross-Runtime Compatibility (Vitest)

[Vitest](https://vitest.dev/) is the compatibility target, not merely a second place the tests happen to run: the testing API aims at being an exact drop-in, so where this engine and Vitest disagree about a matcher, a hook, or how a result is counted, Vitest is right by definition and the difference is a defect unless it is written down here as deliberate. Tests that pass in both therefore serve as GocciaScript validation and as ECMAScript conformance checks at once.

That reference covers what the matchers *mean*, not only the API shape: equality, `Set`/`Map`, error, and `toThrow` behavior is probed against a pinned Vitest release and reconciled. Accepting unmodified Vitest suites is a stated project direction rather than a current guarantee — the divergences listed below are the remaining gap. See [Vision](../VISION.md) for where this is heading.

Bun runs the same tests far faster and is used that way as a proxy, but it is advisory only. A three-way audit of 223 probes found bun and Vitest disagreeing on 30 of 178 matcher probes, in both directions, so bun agreeing is evidence and bun disagreeing is a question — neither is a verdict. [Differential Testing](differential-testing.md) describes how the two roles are enforced per differential suite.

### Running with Vitest

```bash
npx vitest run                    # Run all tests
npx vitest run tests/built-ins/   # Run a category
npx vitest                        # Watch mode
```

Running `tests/` under Vitest needs a local Vitest install and a config that points at those files; the repository pins its own Vitest only for the differential suite lane, under `scripts/differential/`.

### The `vitest` compatibility shim

A suite written against Vitest imports from a bare `vitest` specifier, which would otherwise resolve to nothing. `GocciaTestRunner` ships a small shim inside the binary and resolves that specifier to it by default, so such a suite runs unchanged. Pass `--no-vitest-compat` to leave the specifier unresolvable.

The shim is a runner default: the host prelude (`source/engine/prelude/host.js`) turns the shim on for an engine in test mode (`TGocciaEngine.TestMode`), which `GocciaTestRunner` and `goccia --test` set and the other binaries do not, so in `GocciaRunner` (host or sandbox mode), `GocciaREPL`, and `GocciaBenchmarkRunner` a bare `vitest` import fails to resolve. Resolving a bare specifier that the host cannot honor is a Vitest-shaped promise, and only the hosts that run test files are Vitest-shaped; both also hoist module mocks. There is no CLI flag that turns it on elsewhere. The shim is a prelude of the engine (`source/engine/prelude/vitest.js`), compiled when the engine is built like the others: an import of `vitest` compiles nothing, and a script that changes the built-ins before it does not change the shim. It is built from the engine's own `goccia:test` and `goccia:timers`, also where a test file mocks those modules or an embedder supplies its own, so an embedder that sets `TestMode` also calls `InstallTestingAPI`, or every `vitest` import throws an `Error` that says so, and keeps `TGocciaEngine.ExposeTimers` on, or the shim is not registered and the host's own resolver decides what `vitest` names.

An embedder can also opt in without `TestMode` and without the testing globals: set `TGocciaEngine.ConfigJson` to `{"vitest-compat": "true"}` on the standard host (not `Bare`) and keep `ExposeTimers` on. Tests are then available only by import from `vitest` or `goccia:test`, and `runTests()` from `goccia:test` runs them synchronously and returns the report. Without timers this host does not register the shim either. Module mocks need the pass that hoists `vi.mock` and `vi.unmock` out of a test file before its module graph loads, which `GocciaTestRunner` and `goccia --test` run and this opt-in's host does not run. So in the opt-in `vi.mock` and `vi.unmock` throw an `Error` that says so instead of doing nothing. The members that `GocciaTestRunner` already refuses beside a module mock (`vi.doMock`, `vi.doUnmock`, `vi.resetModules`, `vi.importActual`, `vi.importMock`, `vi.hoisted`) keep their own reasons, prefixed by a note that this host applies no module mocks. The factory form below applies to the hosts that hoist.

The shim re-exports `goccia:test` and adds the `vi` namespace. `vi` exists only in the shim — the engine itself never grows one:

| Member | Behavior |
|---|---|
| `vi.fn` | The engine's `mock` |
| `vi.spyOn` | The engine's `spyOn`, except that a mock of `vi`'s that is already there [stays](#the-rest-of-the-vi-namespace) |
| `vi.mock` | Supported where the host hoists it (`GocciaTestRunner`, `goccia --test`), **factory form only** (see below); throws in the module-only opt-in |
| `vi.unmock` | Supported where the host hoists it; hoisted with `vi.mock`, last directive in source order wins; throws in the module-only opt-in |
| the unsupported members listed [below](#the-rest-of-the-vi-namespace) | Throws, naming the member and why it cannot be honored |

None of these is a silent no-op, and each names its own reason.

#### `vi.mock` — what is supported

`vi.mock(specifier, factory)` replaces a module for the duration of one test file in a host that hoists it (`GocciaTestRunner`, `goccia --test`). The call is **hoisted**: it applies to imports written above it, exactly as in Vitest.

```javascript
import { vi } from "vitest";
import { getRate } from "./rates.js";

vi.mock("./rates.js", () => ({ getRate: () => 42 }));

test("uses the mocked rate", () => {
  expect(getRate()).toBe(42);
});
```

Hoisting works by a pre-pass over the entry test file: before any import is linked, each `vi.mock` specifier is resolved as an import of it in the test file is: from the file's real path ([ADR 0199](adr/0199-import-meta-and-script-imports-follow-the-real-path.md)), by the run's [packages, import map and aliases](module-resolution.md), and under its permissions, so a mock of a module that the file may not import leaves the import refused. A generated module is injected into the loader's virtual-module registry, which resolves ahead of files on disk. The factory is inlined into that generated module verbatim, so it runs in its own module scope, lazily, the first time something imports the mocked module. An `import()`, `import.meta.url` and `import.meta.resolve` in it resolve from the test file, not from the mocked module. The module is compiled under the test file's name with the factory at the line and column it was written at, so an error it throws points into the test file, and it adds nothing to the file's coverage. One limit: inside a factory that holds a JSX element, a location after the element is off by what its transform changed: by lines after an element over several lines, by columns after one on the same line.

Three Vitest behaviors follow from that structure rather than from emulation:

- **A factory normally may not reference variables from the test file** — it is in a different module scope, so such a reference is a `ReferenceError`, as in Vitest. The exact behavior depends on source type, and there is one case where this engine is *looser* than Vitest:

  | Source type | Mocked module imported | Factory referencing a test-file `const` |
  |---|---|---|
  | Module (`.mjs`, a test file [detected as Module](language.md#modules), `--source-type=module`, or `source-type: module`) | statically or dynamically | `ReferenceError` — matches Vitest |
  | Script (`--source-type=script` or `source-type: script`) | statically | `ReferenceError` (TDZ: `Cannot access 'x' before initialization`) |
  | Script ([automatically selected](language.md#modules) or explicit) | dynamically, via `await import()` inside an async callback | **Resolves the variable** — looser than Vitest |

  Under script source type the entry file's top-level `const`/`let` are backed by the global scope, so a factory that runs *after* the test body has initialized them — which only happens when the mocked module is reached by a dynamic `import()` — can see them. Do not rely on this: it is an artifact of script-mode scoping, Vitest rejects the same code, and running the suite under module source type turns it back into an error.
- **Factories are lazy.** A factory for a module nothing imports never runs.
- **Isolation is per file.** The runner builds a fresh engine, module loader, and virtual-module registry per test file, so a mock cannot reach another file.
- **A nested `vi.mock` still hoists, wherever it is written.** The hoister walks the whole file, so a call inside an `if`, a block, a function body, a `test()` callback, a call *callee*, a conditional, an array element, an object property, a class method, or a class static block is hoisted and applied — and a warning is written to stderr naming the file and specifier. This matches Vitest, which walks the whole AST, hoists nested calls, warns, and documents that it will become an error in a future version. Move such a call to the top level.

Matching is by **file**: a consumer that names it differently, through a symbolic link or a Windows short name too, still gets the mock, and a mock applies to code under test and to the test file's own import as one shared instance. That includes an import inside a package, which Vitest leaves real because it does not transform a package in `node_modules`. A CommonJS package or a `.cjs` file can be mocked, though an import of the real one [is refused](module-resolution.md#commonjs-is-refused-not-parsed). An import with a `type` attribute (`with { type: "json" }`, `"text"` or `"bytes"`) gets the factory's exports as well, not data of that type.

#### `vi.mock` — what is not supported

The factory must be a **synchronous arrow function whose body is directly an object literal with plain named properties**. Anything else throws:

| Form | Status |
|---|---|
| `vi.mock(spec, () => ({ a: 1, fn: vi.fn() }))` | Supported |
| `vi.mock(spec)` with no factory (automock) | Throws |
| Spread-based partial mock: `() => ({ ...actual, fn: vi.fn() })` | Throws |
| `async` factory, or one with a block body (`() => { return {...}; }`) | Throws |
| Computed keys, getters, or setters in the returned object | Throws |
| A key that is not an ASCII identifier: `() => ({ "a-b": 1 })` | Throws. Reserved words such as `class` are exported as named exports, and `default` becomes the default export |
| `vi.doMock` / `vi.doUnmock` / `vi.resetModules` | Throws |
| `vi.importActual` / `vi.importMock` / `importOriginal` inside a factory | Throws |
| `vi.hoisted` | Throws |

**In the hosts that hoist (`GocciaTestRunner`, `goccia --test`), these throw on first import of the mocked module, not at the `vi.mock` call.** The `vi.mock` call itself is a no-op by then — the work happened during hoisting — so the error surfaces where the generated module is first evaluated. A mocked module nothing imports never reports its error at all, which matches the laziness Vitest also has.

Export names are read statically from the factory's returned object literal, because the engine resolves named imports at link time and a generated module must declare its exports up front. That is what rules out spread-based partial mocks — a real gap, and the most likely reason an unmodified Vitest suite will not run as-is.

Automock throws because it would have to execute the real module's top-level code and then deep-wrap its exports (functions to spies, classes to mock constructors, arrays to empty arrays); none of that machinery exists yet. `vi.doMock`, `vi.doUnmock`, and `vi.resetModules` throw because they need the module cache mutated after load, which the loader has no eviction path for. `vi.importActual` and `vi.importMock` throw because the registry holds one module per resolved address, so once an address is shadowed the real module is no longer reachable. `vi.hoisted` throws because the factory is relocated into its own module scope, which is precisely what `vi.hoisted` exists to work around.

Further divergences from Vitest worth knowing:

- A missing export is reported **eagerly, at link time**, as `Module "./m.js" has no export named "x"`; Vitest reports it lazily, at property access. GocciaScript raises it as a `SyntaxError` before any module of the test file's graph evaluates.
- In the hosts that hoist, an **aliased or namespaced callee silently does nothing**: `import { vi as v } from "vitest"; v.mock(...)` is not hoisted and never applies. This is Vitest parity — Vitest's hoist is a syntactic transform that matches only the literal `vi.mock` / `vitest.mock` spellings — but it is silent in both, so prefer the literal spelling. In the module-only opt-in every spelling throws at the call, as nothing is hoisted there.
- A **non-string specifier is skipped**, since the address cannot be resolved before evaluation.
- A test-file `var` (under `--compat-var`) referenced from a factory is a `ReferenceError` under module source type, where Vitest yields `undefined`. Under script source type a static import sees `undefined`, as in Vitest, and a dynamic `import()` resolves the variable, as for `const` in the table above.

#### The rest of the `vi` namespace

| Member | Status |
|---|---|
| `vi.fn`, `vi.spyOn` | Supported — the engine's `mock` and `spyOn`, registered so the bulk members below can drain them; `vi.spyOn` on a method or accessor that is such a mock already returns that mock |
| `vi.mocked`, `vi.isMockFunction`, `vi.defineHelper` | Supported, as in Vitest; a `defineHelper` helper's failure keeps its own stack, where Vitest's points at the caller |
| `vi.stubGlobal`, `vi.unstubAllGlobals` | Supported |
| `vi.stubEnv`, `vi.unstubAllEnvs` | Supported, over an injected `process.env` |
| `vi.clearAllMocks`, `vi.resetAllMocks`, `vi.restoreAllMocks` | Supported — `restoreAllMocks` restores each spy once and keeps its recorded calls, and the other two still reach it afterwards |
| The fake-timer family | Supported — see [Fake timers](#fake-timers) |
| `vi.waitFor`, `vi.waitUntil` | Throws — async polling, which needs a suspension point |
| `vi.hoisted` | Throws |
| `vi.doMock`, `vi.doUnmock`, `vi.resetModules` | Throws |
| `vi.importActual`, `vi.importMock`, `vi.mockObject`, `vi.dynamicImportSettled` | Throws |
| `vi.setConfig`, `vi.resetConfig` | Throws |

`vi.stubGlobal` records the value a name held before its **first** stub, so restubbing the same name repeatedly still unwinds to the original, and `vi.unstubAllGlobals` deletes a name that did not exist rather than leaving it behind as an undefined global. `vi.stubEnv` and `vi.unstubAllEnvs` behave the same way over `process.env`, and match Vitest's remaining details: the value is coerced with `String()`, and an `undefined` value deletes the variable instead of setting it.

#### Fake timers

`GocciaTestRunner` provides `setTimeout`, `clearTimeout`, `setInterval` and `clearInterval` over a **virtual timer queue**, and the whole Vitest fake-timer family on top of it:

| Member | Notes |
|---|---|
| `vi.useFakeTimers([config])` | Only `config.now` is read; see below |
| `vi.useRealTimers()`, `vi.isFakeTimers()` | |
| `vi.setSystemTime(dateOrMs)`, `vi.getMockedSystemTime()`, `vi.getRealSystemTime()` | |
| `vi.advanceTimersByTime(ms)` / `vi.advanceTimersByTimeAsync(ms)` | |
| `vi.advanceTimersToNextTimer()` / `vi.advanceTimersToNextTimerAsync()` | |
| `vi.runAllTimers()` / `vi.runAllTimersAsync()` | |
| `vi.runOnlyPendingTimers()` / `vi.runOnlyPendingTimersAsync()` | |
| `vi.getTimerCount()`, `vi.clearAllTimers()` | |
| `vi.advanceTimersToNextFrame`, `vi.runAllTicks` | Throw — no `requestAnimationFrame`, and no `process.nextTick` queue (promise jobs run on the engine microtask queue, which the `…Async` members already drain) |
| `vi.setTimerTickMode` | `"manual"` is accepted and does nothing — it names the only behaviour there is. Every other mode throws: they advance the clock against real elapsed time, which no GocciaScript clock measures |

Every implemented member except the four getters (`isFakeTimers`, `getTimerCount`, `getMockedSystemTime`, `getRealSystemTime`) returns `vi` (the `…Async` members a promise of it), so calls chain; the members that throw are in the last two rows above. The semantics were probed against the pinned Vitest 4.1.10 — whose fake timers wrap `@sinonjs/fake-timers` — rather than read off its documentation, and are locked in by a [vitest-gated differential suite](differential-testing.md). The details worth knowing:

- **`advanceTimersByTime` runs no microtasks between timers.** A promise callback a timer queued waits until the advance returns. The `…Async` variants drain the microtask queue before the first timer and again after each one, which is the ordering a suite awaiting between ticks depends on.
- **Timers due at the same instant fire in registration order.** Ties break on creation time, then on id.
- **A zero-delay timer scheduled from inside a running timer is due one virtual millisecond later**, not at the current instant. That is what keeps a `setTimeout(f, 0)` chain from looping forever inside one advance.
- **An interval reschedules from its previous due time**, so it does not drift, and one advance fires every tick it crossed.
- **`runAllTimers` gives up after 10000 timers** with `Aborting after running 10000 timers, assuming an infinite loop!`.
- **`runOnlyPendingTimers` ticks to the latest due time among the timers pending when it was called** — so a timer one of them schedules inside that window still fires, and one scheduled beyond it stays pending.
- **A throwing timer callback stops the run only for some members.** Under `advanceTimersByTime` and `runOnlyPendingTimers` the first exception is recorded, the remaining timers still run, the clock reaches the instant it was asked for, and the error is rethrown when the advance ends. Under `runAllTimers` and `advanceTimersToNextTimer` it stops there and everything behind it stays pending. The three genuinely differ in Vitest, and each was probed on its own.
- **`setSystemTime` moves the wall clock without letting time pass.** Every pending timer keeps its remaining delay, forwards and backwards. It takes a number, a `Date`, or **anything else `new Date(...)` accepts** — a date string included. It works without `vi.useFakeTimers` too, freezing `Date` only and leaving timers and monotonic time alone.
- **A fractional delay is truncated; a fractional advance is banked.** `setTimeout(fn, 1.5)` is due at 1ms, but `advanceTimersByTime(1.5)` followed by `advanceTimersByTime(0.5)` moves the clock by a full 2ms and fires a timer due there. Both halves are Vitest's, and the pairing is unintuitive enough to be worth stating.
- **`Date`, `new Date()`, `Temporal.Now`, `performance.now()`, `event.timeStamp` and `console.time` all follow the mocked clock**, because it is installed on the [host environment](host-environment.md) rather than patched onto a global. `performance.now()` reports elapsed *virtual* time from the moment fake timers were installed, and a `setSystemTime` jump does not move it. `vi.useFakeTimers()` without `now`, `vi.getRealSystemTime()` and `vi.useRealTimers()` use the clock under the mock, the engine's own ([Host Environment — Mocked Clocks](host-environment.md#mocked-clocks)).
- **Fake-timer state is not reset between tests.** Vitest leaves the clock installed for the rest of the file, and so does GocciaScript; each test file gets a fresh engine, so nothing leaks across files.
- **`AbortSignal.timeout()` is not faked.** Its timer stays on the real timers' clock, so advancing the fake clock does not fire it and `getTimerCount()` does not count it; it aborts once the run has nothing else to do, or when the test that started it ends, as a real timer would ([ADR 0258](adr/0258-abortsignal-timeout-aborts-from-its-timer-task.md)). That is parity, not a gap: Vitest does not fake it either, because it is not one of the globals its clock replaces. A suite that needs an abort under fake timers should drive an `AbortController` from a timer callback instead.

Five shapes deliberately diverge from Vitest:

- **A timer id is a number**, as it is on the web. Vitest runs in Node, where the fake clock hands back a `Timeout` object with `ref`/`unref`/`refresh`; GocciaScript has no Node timer object to imitate and no event loop for those methods to mean anything to. `clearTimeout` takes either, which is what suites actually depend on.
- **`vi.useFakeTimers(config)` honours only `now`.** `toFake` has nothing to select from — there is one timer queue and it is always the faked one — and `shouldAdvanceTime` / `advanceTimeDelta` describe real elapsed time, which no GocciaScript clock measures. Both are ignored rather than rejected, so a suite that passes them still runs.
- **A non-finite system time is refused.** `vi.setSystemTime(NaN)`, an out-of-range date, or a string `Date` cannot parse, all throw a `TypeError`. Vitest admits them and leaves `Date.now()` reporting `NaN`; here the mocked clock reaches JavaScript as an integer nanosecond count on the [host environment](host-environment.md), so there is nothing for a `NaN` to be, and every consumer of the virtual clock quietly stops working once one is admitted.
- **An advance that can never finish is aborted.** A `setInterval` with a period of `0` re-arms at the instant it just ran, so the clock can never move past it; Vitest hangs forever on that shape and GocciaScript throws instead. Short of that the behaviour matches: every tick lands on the same instant, and the advance still finishes where it was asked to.
- **An infinite timeout is 1ms.** A timeout past 2^31 − 1 is 1ms here as in Vitest's fake clock (`delay > maxTimeout ? 1 : delay`), but Vitest first makes a delay that is not finite 0, so `setTimeout(fn, Infinity)` runs at once there and after 1ms here, and `setInterval(fn, Infinity)` first fires at 1ms instead of 0 ([ADR 0384](adr/0384-a-timeout-past-the-long-range-is-1-ms.md)).

##### Without fake timers

The queue is still virtual when `vi.useFakeTimers()` was never called: no wall time passes, and the clock jumps to the next timer's due time whenever the engine would otherwise have nothing left to do. In practice that means an `await` on a promise a timer will settle:

```javascript
test("a timer settles the awaited promise", async () => {
  const value = await new Promise((resolve) => setTimeout(() => resolve(42), 5000));
  expect(value).toBe(42); // instantly — only the virtual clock moved
});
```

A delay is therefore an ordering key, not a duration. A timer-driven suite runs at full speed and reproducibly, and an uncleared `setInterval` cannot hang the run: the drains while a file loads, after a test body and after its hooks run intervals only while a timer that is not an interval is still pending, and every drain is bounded by [the timer limit](errors.md#the-timer-limit), which the load, the `describe` functions with what they start (one limit for all of them, which an aborted suite gives back whole), each test with its `beforeEach` hooks, each drain after its body or a hook, and the hooks from there to the next test have anew. A test, or its `beforeEach` hook, that waits while timers spend that limit, an interval's ticks included, fails alone with the limit's error, with `--test-timeout` or without it ([ADR 0393](adr/0393-a-test-that-waits-while-timers-spend-the-limit-fails-alone.md)); the timers its function started go with it, and its hooks' stay for its teardown. A hook that waits so gives up its own timers only once the teardown after it has run, and none that an earlier hook started ([ADR 0418](adr/0418-what-a-failing-test-hook-left-pending-stays-until-the-hooks-that-follow.md)). Under `--test-timeout` a chain of timers that are no interval meets the limit inside the test's deadline instead, and the timers of the test's function go with it, or every timer while a hook of a suite waits, as [ADR 0347](adr/0347-a-run-fires-at-most-10-000-of-the-virtual-timers-started-since-its-first.md) has it. A test that awaits an interval's ticks still gets them: while a test awaits, its intervals run on their own ([ADR 0259](adr/0259-idle-drains-run-intervals-while-another-timer-is-pending.md)).

Eight more rules make real mode predictable:

- **Timers a test file starts while it loads run while it loads**, intervals included, as a browser loading the same script would run them, until only intervals are left. An asynchronous web-platform-tests test that starts an interval and a timeout sees both fire.
- **Timers a test body schedules run at the end of that test**, not at some later idle point. A `setTimeout` written inside a `test()` fires once the body has returned, before the test's teardown and the next test, and every interval runs with those timeouts. A timeout that a hook or the file started runs then only when it is due no later than the last that the body left, so a watchdog that `beforeEach` sets and `afterEach` clears does not fire ([ADR 0433](adr/0433-a-timer-in-a-test-file-lasts-as-long-as-what-started-it.md)).
- **A `data:` URL's response a test does not await arrives before that test ends.** It comes in a fetch task, not a microtask ([ADR 0284](adr/0284-a-data-urls-fetch-response-comes-in-a-fetch-task.md)), and the end-of-test drain runs the waiting fetch tasks before the timers, so a rejection it leaves fails the test that started it. A test that times out drops the fetch tasks it queued.
- **A timer started from a task nested more than 5 timers deep waits at least 4ms**, as HTML clamps it, an interval's own ticks included: one started outside a timer runs six ticks at once, and each one after that 4ms after the last. A zero-period interval or a zero-delay chain therefore lets later timers run. An `AbortSignal.timeout()` is not clamped, and a timer's nesting ends when its callback returns: a timer started from a microtask the callback queued, or from a task that is not a timer's (a `FinalizationRegistry` cleanup, a `fetch` settling), starts at nesting level 0. Fake timers do not clamp, as Vitest's do not.
- **Timers due at the same instant run in the order they were started**, as HTML orders them. An interval counts as started again once its callback and the microtasks it queued have run, so a timeout started before its next tick, from the callback or from a promise callback, runs ahead of that tick. Fake timers keep Vitest's order instead: creation time, then id.
- **A timer lasts as long as what started it** ([ADR 0433](adr/0433-a-timer-in-a-test-file-lasts-as-long-as-what-started-it.md)). One of a test, its `beforeEach` and `afterEach` hooks, their cleanups or its `onTestFinished` callbacks ends with the test, one of a suite's `beforeAll` or `afterAll` with the suite, and one of the file's own code or of a `describe` function with the file. So an `afterEach` can wait for the next tick of an interval that `beforeEach` started, and every test of a suite for one of `beforeAll`'s, as in Vitest, but an uncleared interval of a test cannot fire inside the next test, where Vitest's does. The timeouts that a test's or a nested suite's hooks leave run once its teardown is done, and its intervals are dropped then. A chain of timeouts that never ends goes on until it spends [the timer limit](errors.md#the-timer-limit) or a timeout of something else comes first, a watchdog of the suite say; in that case it goes on when a later test waits. A test that `--test-timeout` ends loses its function's timers at once. Fake-timer state is untouched by this — that queue belongs to the suite.
- **A timer callback that throws fails the test that scheduled it**: it is reported as `uncaught exception in a timer callback`. A test's `beforeEach`, `afterEach` and `onTestFinished` hooks and their cleanups count as the test, and the timers they leave run before the next test starts. One that a `beforeAll` or `afterAll` hook or a `beforeAll` cleanup schedules and that throws while it waits, or that a nested suite's `afterAll` or cleanup leaves, fails that hook. A timer that `beforeAll` leaves, or an interval the loading file leaves, runs while the tests after it do, and `beforeAll`'s timeouts at the latest at the end of its suite: when it throws, no test fails for it, but the file does, with `Uncaught exception outside a test`. So does one that throws while the file loads ([ADR 0353](adr/0353-the-test-runner-gives-a-timer-s-exception-to-the-hook-test-or-file-that.md)). It is not delivered to whatever frame happened to be awaiting, so a `try`/`catch` around an unrelated `await` will not see it and that `await` still resolves normally. This is Node's shape — an uncaught top-level error — rather than an exception at the wait. Once the file's report is done no test is left to take it, so a timer the tests left (one the file's own `afterAll` starts, say) that throws then fails the file as an uncaught error, as a throwing queued callback does then: the file's test results stand, the error is one more failure, and the work still pending goes with it. Outside a test runner the same exception fails the run ([Errors — Timer callbacks](errors.md#timer-callbacks)).
- **Real outstanding work outranks virtual time.** While a `fetch` or an `Atomics.waitAsync` is still in flight, no timer runs: the event loop (`RunEventLoop` in `Goccia.HostAPI`) settles the waits that fall due and waits for the fetches before it fires the next timer. Without that rule `Promise.race([fetch(url), timeoutAfter(ms)])` resolved to the timeout every time, whatever `ms` was, because the virtual clock costs nothing to advance.

`performance.now()` is worth one note of its own: while timers are faked it measures elapsed virtual time from the install, so it is not on the same timeline as `performance.timeOrigin` (which keeps reporting the engine's own origin). Leaving fake timers puts it back on that timeline. `event.timeStamp` and `console.time` read the same clock, so a `console.time` that runs across `useFakeTimers()` or `useRealTimers()` measures from one timeline to the other and can print a negative time, as in Vitest.

##### `goccia:timers`

The engine surface underneath is importable on its own, for a suite that does not use the Vitest shim:

```javascript
import { useFakeTimers, advanceTimersByTime, useRealTimers } from "goccia:timers";
```

It exports the same operations plus the four timer globals, but speaks in epoch milliseconds rather than `Date` objects and returns `undefined` rather than chaining. Wrapping that in Vitest's shapes is exactly what the `vi` members do.

#### `process.env`

GocciaScript has no `process`. `vi.stubEnv` writes to whatever one the host injected, so a suite that needs it supplies it — the same `--global` and `--globals` options `GocciaRunner` has, now on `GocciaTestRunner` too:

```bash
./build/GocciaTestRunner suite.test.ts --global 'process={"env":{}}'
./build/GocciaTestRunner suite.test.ts --globals=env.json
```

`--globals` takes JSON, JSON5, TOML or YAML, or a JavaScript or TypeScript module's named exports, so a file of preset variables works as well as an empty object:

```json
{ "process": { "env": { "API_BASE": "http://localhost" } } }
```

Globals are injected before the testing API is installed and before the file runs, so a module that reads `process.env` at import time sees it wherever `vitest` sits in the import order. A test file can also just define `globalThis.process = { env: {} }` itself.

Nothing is inherited from the machine's real environment. A suite reading a variable it never stubbed sees the same thing everywhere, and the engine reads no ambient process state — wall time, time zone and randomness all arrive through an [injected host environment](host-environment.md) too.

With no `process` at all, `vi.stubEnv` throws and names the two options rather than silently doing nothing.

#### Why the other members throw

`vi.waitFor` and `vi.waitUntil` throw even though fake timers now exist, because a fake clock is not what they need. They are async polling APIs: each retries its callback on an interval until it passes or a timeout elapses, which needs execution to suspend and resume between attempts. GocciaScript's runner has no such primitive — `await` is a synchronous drain, as [Async Tests](#async-tests-promises) describes, and the virtual timer queue only moves when a test moves it — so a poll loop would spin without anything ever being able to change the condition. Both members report that reason by name.

`vi.resetModules` throws because the loader has no cache-eviction path.

### Writing Cross-Compatible Tests

When writing tests that should pass in both environments, follow these patterns:

**Collections** --- `Map` and `Set` equality is order-insensitive in both environments, so compare the collections directly:

```javascript
expect(map).toEqual(new Map([["a", 1]]));
expect(set).toEqual(new Set([2, 1]));
```

**GocciaScript-specific behaviors** --- Some tests exercise GocciaScript extensions or intentional divergences from the spec (e.g., `Math.clamp`, emoji identifiers). These will fail in Vitest since standard JS doesn't support them. This is expected.

**Async context** --- A suite whose library keeps per-request state in `AsyncLocalStorage` runs unchanged: `node:async_hooks` is present in `GocciaTestRunner`, and the engine propagates the context across `await` and every promise-reaction continuation. See [Async Context](built-ins-async-context.md) for the surface and the two things that are out of scope (host-scheduled callbacks and the `async_hooks` observer API).

### Known Vitest Divergences

| Category | GocciaScript | Standard JS |
|----------|-------------|-------------|
| `Math.clamp` | Supported (TC39 proposal) | Not available |
| Emoji identifiers | Supported | Not supported by V8/Rollup |
| Global `parseInt`, `isNaN`, etc. | Available as shims; prefer `Number.*` | Available as global functions |
| `mock()` / `spyOn()` | Standalone globals | `vi.fn()` / `vi.spyOn()` (Vitest) or `jest.fn()` / `jest.spyOn()` (Jest) |
| `describe.skip.for`, `describe.only.for`, `describe.todo.for` | Skip, focus or mark the suites todo, as `test.skip.for` and the others do, each calling its function | Vitest 4.1.10 ignores the modifier and registers the suites as `describe.for` does |
| `vi.mock` factories | Must directly return an object literal; no automock, no spread-based partial mock | Any factory shape; automock and `importOriginal` partial mocks supported |
| Missing export on a mock | Reported eagerly at link time as a `SyntaxError`, before any module evaluates | Reported lazily, at property access |
| `process` | Not provided; inject one with `--global` / `--globals` when a suite needs it | The real process environment and the rest of the Node `process` API |
| `import.meta.env` | Not available; `vi.stubEnv` writes to `process.env` | Vite populates it, and `vi.stubEnv` writes there |
| Timer ids | Numbers, as on the web | Node `Timeout` objects with `ref`/`unref`/`refresh` |
| Timers without `vi.useFakeTimers()` | Virtual: the clock jumps to the next due timer when the engine would otherwise wait, so a delay is an ordering key rather than a duration | Real elapsed time on the event loop |
| 12-hour `Intl` time separator | U+202F (narrow no-break space) before AM/PM | U+0020 in Node 24 (ICU 77.1) and bun 1.3 |

One of those rows is worth expanding, because it cost a debugging session before it was written down:

**The 12-hour time separator** is a data difference, not a formatting one. GocciaScript formats dates with the ICU it loads ([Intl — Data Strategy](built-ins-intl.md#data-strategy)), and since CLDR 42 ICU's `en` time patterns put U+202F (narrow no-break space) before the day period; the ICU that Node 24 and bun 1.3 ship emits U+0020 for the same pattern. It applies to every 12-hour format — `timeStyle: "short"`, an explicit `hour`/`minute` skeleton, and `toLocaleTimeString` alike. A test written as `/^\d{2}:\d{2} (AM|PM)$/` therefore fails against `06:04 AM` for a reason nothing in the output shows. Match with `\s` or a character class covering both code points rather than a literal space. This is a deliberate divergence and stands: the locale data in use is the source of truth.

## Related documents

- [Testing](testing.md) --- test organization, directory layout, running tests, and test principles
- [Built-ins](built-ins.md) --- test assertion built-in reference
- [Async Context](built-ins-async-context.md) --- `node:async_hooks` for suites whose code under test carries per-request state
