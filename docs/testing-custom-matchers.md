# Custom Matchers

*Adding your own matchers with `expect.extend`, using them inside other values, and the `equals` they are given.*

## Executive Summary

- **`expect.extend` adds matchers** --- Each function you pass becomes a method of every `expect(value)`, with `.not`, `.resolves` and `.rejects` working as for the built-in matchers
- **Each one is an asymmetric matcher too** --- `expect.name(...)` and `expect.not.name(...)` can stand for a value anywhere the deep-equality matchers compare, as in Vitest
- **`this` carries the matcher's context** --- `this.isNot`, `this.equals` and the testers `this.utils.iterableEquality` and `this.utils.subsetEquality`
- **`this.equals` is Vitest's `equals`** --- `equals(a, b, customTesters, strictCheck)` compares with the testers you list and, with `strictCheck`, counts keys holding `undefined` and holes
- **A few Vitest details differ** --- The context holds less than Vitest's, and the matcher objects have no public fields; [Differences from Vitest](#differences-from-vitest) lists them

## Adding a matcher

A matcher is a function that takes the value under test, then the arguments the test passed. It returns an object with `pass`, whether the value matched, and `message`, a function that explains a failure.

```javascript
expect.extend({
  toBeDivisibleBy(received, divisor) {
    return {
      pass: received % divisor === 0,
      message: () => `expected ${received} to be divisible by ${divisor}`,
    };
  },
});

test("divisibility", () => {
  expect(10).toBeDivisibleBy(5);
  expect(10).not.toBeDivisibleBy(3);
});
```

Return `pass` as if the assertion were not negated. The runner inverts it for `.not`, and it calls `message` only when the assertion fails.

`expect.extend` takes any number of matchers in one object. A name that is already a matcher or a member of `expect` is replaced, and so is a matcher added earlier under the same name: the last one added wins.

## Async matchers

A matcher can be `async`, for example when it has to wait for a file or a timer before it knows the answer. Call it the same way, and `await` the assertion:

```javascript
expect.extend({
  async toBeEvenLater(received) {
    await Promise.resolve();
    return {
      pass: received % 2 === 0,
      message: () => `expected ${received} to be even`,
    };
  },
});

test("waits for the answer", async () => {
  await expect(4).toBeEvenLater();
  await expect(3).not.toBeEvenLater();
});
```

The assertion returns a Promise. It resolves when the matcher's answer passes, and rejects with the matcher's `message` when it fails, so the `await` fails the test. `.not`, `.resolves` and `.rejects` work too: `await expect(Promise.resolve(4)).resolves.toBeEvenLater()`. If the async matcher throws, the assertion rejects with that error.

Always `await` it. Its `expect` call counts for `expect.assertions()` and `expect.hasAssertions()` when you make it ([Counting assertions](testing-api.md#counting-assertions)), so one you forget to await still counts for its own test, and never for a later one. If it then fails, the failure is an unhandled rejection: it fails that test, or the file when the test has already ended.

This works for any object with a `then` method, not only a Promise. The assertion calls `then` with a function that checks the answer, and returns what `then` returned; for a Promise whose `then` is the built-in one, it returns a Promise of its own that settles the same way. A function with a `then` is not settled this way, in Vitest either.

A script that changes the built-ins cannot change the verdict this way. A `then` it adds to `Object.prototype` does not make a result a thenable. A Promise whose `then` is the built-in one, such as an async matcher's, is awaited, or settled through the `then` the engine started with when its constructor might not be the engine's `Promise`, so a script's `Promise.prototype.then`, `Promise[Symbol.species]` or `Promise.prototype.constructor` does not reach the verdict. Vitest uses them ([Differences from Vitest](#differences-from-vitest)).

The asymmetric form, `expect.name(...)` inside another value, is not awaited ([Using a matcher inside another value](#using-a-matcher-inside-another-value)).

## Using a matcher inside another value

Every matcher you add is also an asymmetric matcher, like `expect.any(Number)`. Call it on `expect` with the same arguments, and put it where a value is expected:

```javascript
test("an order total", () => {
  expect({ id: 7, total: 30 }).toEqual({
    id: expect.any(Number),
    total: expect.toBeDivisibleBy(10),
  });
  expect({ total: 31 }).toEqual({ total: expect.not.toBeDivisibleBy(10) });
});
```

`expect.toBeDivisibleBy(10)` matches a value your matcher passes for. `expect.not.toBeDivisibleBy(10)` matches a value it fails for.

It works wherever the matchers compare by deep equality. That includes `.toEqual()`, `.toStrictEqual()`, `.toMatchObject()`, the call and return-value matchers, `.toThrow()` (which tests the thrown value), `.toContainEqual()` and `.toHaveProperty()`. It also works inside `expect.objectContaining()`, `expect.arrayContaining()`, and the members of a `Set` or `Map`.

The matcher is called with the value found there, then the arguments you gave it. Only `pass` is read from what it returns, and only whether it is truthy. A result without `pass` does not match, and neither does an async matcher's Promise, so its `expect.not` form matches any value, as in Vitest. An error the matcher throws fails the assertion with that error.

In messages it prints with its arguments, as `toBeDivisibleBy<10>`, or `not.toBeDivisibleBy<10>` for the `expect.not` form, inside another value too: `Expected { n: 3 } to equal { n: toBeDivisibleBy<10> }`. Its `toAsymmetricMatcher()` returns that text with its arguments in full, and its `toString()` returns the name alone, `not.` included. An argument that holds the matcher itself prints it there as `[Circular]`, and an argument whose getter throws leaves the matcher printed by its name, as `{ n: toBeDivisibleBy }`, so the test fails with the assertion's message, where Vitest fails it with a `PrettyFormatPluginError` that carries what the getter threw. In a message the arguments print as the items of a list in the matcher's place, so they stop at the depth such a list's items would, and a matcher nested past that depth prints as `[toBeDivisibleBy]`: one nested in its own arguments stops growing as a nested array does.

Two of these matchers compared with each other are equal when one `expect.extend` call added them under the same name, they have the same polarity and they have equal arguments. Under `.toEqual()`, two matchers with different names but equal arguments are equal too, because Vitest compares them as plain objects. `.toStrictEqual()` tells them apart.

A matcher's arguments can hold the matcher itself, directly or through objects, arrays, `Set`s, `Map`s or other matchers. Two such matchers are compared as Vitest compares two objects that hold themselves: when the comparison meets the same two matchers again inside their own arguments, that pair counts as equal, and meeting one of them beside a different partner makes the two unequal. `.toStrictEqual()` starts that path again at the first array it meets, as it does for any value ([Testing API](testing-api.md)), so a matcher met again below that array is compared afresh. That is what `.toEqual()`, `.toStrictEqual()`, the call matchers and `this.equals` do in Vitest too; `.toMatchObject()` differs ([Differences from Vitest](#differences-from-vitest)).

## The matcher's context

Inside a matcher, `this` holds:

| Member | What it is |
|--------|-----------|
| `this.isNot` | `true` under `.not`. In the asymmetric form, `true` for `expect.not.name(...)` |
| `this.equals(a, b, customTesters?, strictCheck?)` | Vitest's deep equality, described below |
| `this.utils.iterableEquality` | The tester that compares `Set`s, `Map`s and other iterables by their contents |
| `this.utils.subsetEquality` | The tester that matches an object against a subset of its keys, as `.toMatchObject()` does |

Write the matcher as a method, as the examples do, not as an arrow function, so that it receives `this`.

## `this.equals`

`this.equals(a, b)` compares two values the way Vitest's `equals` does. Called with no testers, it compares Dates, RegExps, URLs, errors, boxed primitives and Temporal values by what they hold, and any other object by its own enumerable keys. That makes it looser than `.toEqual()`: a `Set`, a `Map` or another iterable has no such keys, so any two `Set`s, or any two `Map`s, are equal to it. Pass `this.utils.iterableEquality` to compare their contents.

The third argument lists the testers to use. A tester is a function that takes two values and returns `true` or `false` to decide, or `undefined` to leave the pair to the next tester and then to the comparison itself:

```javascript
const sameLastDigit = (a, b) =>
  typeof a === "number" && typeof b === "number" ? a % 10 === b % 10 : undefined;

expect.extend({
  toEqualByLastDigit(received, expected) {
    const testers = [sameLastDigit, this.utils.iterableEquality];
    return {
      pass: this.equals(received, expected, testers),
      message: () => "expected the same last digits",
    };
  },
});

test("last digits", () => {
  expect({ a: 1, b: [12] }).toEqualByLastDigit({ a: 11, b: [2] });
  expect(new Set([3])).toEqualByLastDigit(new Set([13]));
});
```

The testers are asked about every pair of values the comparison reaches, the outer pair first, in the order you list them. A tester's `this` holds `equals`, and its third argument is the list of testers, so a tester can compare parts of its pair with the same testers. An asymmetric matcher on one side decides before any tester is asked. When both sides are matchers, the testers are asked first, and then the two matchers are compared. Whatever a tester returns, other than `undefined`, is the answer, returned as it is.

The fourth argument, `strictCheck`, makes the comparison count a key that holds `undefined`, and tell a hole in an array from `undefined`. Without it, `{ k: undefined }` equals `{}` and `[, 1]` equals `[undefined, 1]`. With it, neither does.

`strictCheck` applies to the comparison you call, not to the ones a tester makes. `iterableEquality` compares the members of a `Set` without it, as in Vitest.

`subsetEquality` passes when the object has each key of the subset, holding an equal value, at every depth. `this.equals(received, expected, [this.utils.iterableEquality, this.utils.subsetEquality])` is the comparison Vitest's `.toMatchObject()` makes.

## Differences from Vitest

- **The context is smaller.** Vitest's `this` also holds `customTesters`, `promise`, `currentTestName`, the snapshot state and more, and its `this.utils` holds `matcherHint`, `printReceived`, `printExpected`, `diff` and `stringify`. GocciaScript has no `expect.addEqualityTesters`, so there are no registered testers to pass on.
- **The matcher objects have no public fields.** Vitest's have `sample`, `inverse` and `$$typeof` and a `getExpectedType()` method, and each name has a class of its own. Here they share one class and keep their arguments private.
- **`Set`s and `Map`s are read through the engine's own methods.** When a `Set` or `Map` has the built-in prototype and none of its own `has`, `get`, `size`, `constructor` or iterator, `iterableEquality` reads it through the methods the engine started with. A script that replaces `Set.prototype.has` therefore changes nothing. Its `Symbol.toStringTag` is still read, as Vitest reads it. A subclass, or one with methods of its own, is read through its methods, as in Vitest.
- **`pass` counts by its truthiness.** In Vitest the asymmetric form returns `pass` as the matcher gave it, so `this.equals(4, expect.name())` can return `1`, and a `pass` of `1` does not match inside a `Set`. Here the asymmetric form always answers `true` or `false`.
- **`expect.toBeOneOf()` compares as the plain matchers do** inside `this.equals` too: without `iterableEquality`, though it still compares `Set` and `Map` contents ([Test Framework API](testing-api.md#deep-equality)).
- **`message` is read more freely.** Vitest calls `message` and throws a `TypeError` when it is a string or missing. Here a string is used as the message, and a missing one gives the matcher's name. On a failure `message` is read twice, where Vitest reads it once.
- **Built-ins a script changed are not used.** For a Promise the matcher returns, Vitest calls the `then` it finds, a script's `Promise.prototype.then` included, and it takes a `then` on `Object.prototype` as making any result a thenable. Here neither changes the verdict.
- **A `then` is found through own properties.** A `Proxy` whose `then` comes only from its `get` trap is not a thenable here; Vitest calls that `then`.
- **Assertions return less.** A matcher whose result has no `then` returns `undefined` from the assertion, where Vitest returns its chai assertion; so does a thenable whose `then` returns `undefined`. With `.resolves` and `.rejects` the assertion returns a Promise, where Vitest returns a thenable of its own. A failed assertion throws an `AssertionError`, where Vitest throws an `Error`.
- **An unawaited failure fails the test or the file.** It fails the test when it comes before the test ends, and the file when it comes later. In Vitest the test passes and the run fails with an unhandled rejection.
- **Two matchers under `.toMatchObject()` compare their arguments in full.** Vitest compares them as a subset, so `expect({ k: expect.objectContaining({ a: 1, b: 2 }) }).toMatchObject({ k: expect.objectContaining({ a: 1 }) })` passes there and fails here. When the arguments lead back to the matchers, a pair met again beside a different partner is unequal here, as under `.toEqual()`, where Vitest's subset comparison can still pass it.
- **Some shapes are not special-cased.** An object of your own with an `asymmetricMatch` method is compared as a plain object ([#3044](https://github.com/frostney/GocciaScript/issues/3044)). Immutable.js collections and DOM nodes get no case of their own. A matcher you add never equals a built-in matcher such as `expect.arrayContaining()` when the two are compared with each other.

## Related documents

- [Test Framework API](testing-api.md) --- the built-in matchers, mocks, hooks and async patterns
- [Differential Testing](differential-testing.md) --- how the matchers are checked against Vitest
