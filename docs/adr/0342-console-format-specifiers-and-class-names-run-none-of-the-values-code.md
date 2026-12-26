# console.log formats its arguments and names an object's class as Node 24 does, running none of the value's code

**Date:** 2026-12-25
**Area:** `console`
**Refines:** [ADR 0331](0331-printing-a-value-runs-none-of-its-code.md), which kept the printed forms but left out
format specifiers and the class name Node puts before an object. The rest of it stands.
**Related:** [#3494](https://github.com/frostney/GocciaScript/issues/3494),
[#3493](https://github.com/frostney/GocciaScript/issues/3493),
[Built-ins: Console](../built-ins.md#console), [Format specifiers](../built-ins.md#format-specifiers)

## Context

`console.log("%s is %d", "x", 5)` printed `%s is %d x 5`: `prelude/console.js` applied none of the Console
Standard's format specifiers. The standard's Formatter converts the argument for `%s` with `String`, and for `%d`,
`%i` and `%f` with `parseInt` or `parseFloat`; each of those calls the value's own `toString`, `valueOf` or
`Symbol.toPrimitive`, and a getter or Proxy trap on the way. Node 24's `util.format`, which the other printed forms
already follow, does the same for `%d` (with `Number`), `%i` and `%f`, and for `%s` calls `String(value)` unless the
first `toString` or `Symbol.toPrimitive` function on the object's chain belongs to a prototype whose constructor is
one of V8's own globals, in which case it prints the object as `util.inspect` does at depth 0. Since ADR 0331,
printing a value runs none of its code.

The printed forms also left out the class: `console.log(new A())` printed `{ x: 1 }` where Node prints `A { x: 1 }`,
and a promise, a weak collection, an iterator, a `URL` or a `Headers` printed as a plain object. Node finds the name
by reading `constructor` up the chain and calling `instanceof`, reads `Symbol.toStringTag` with a get, and prints a
`URL`, `URLSearchParams` or `Headers` through a `util.inspect.custom` method of its own; each of those can run the
value's code.

## Decision

- **The specifiers are Node 24's**: `%s`, `%d`, `%i`, `%f`, `%o`, `%O`, `%c` and `%%`, applied by the methods that
  take the standard's data (`log`, `info`, `debug`, `warn`, `error`, `trace`, `assert`, `group`,
  `groupCollapsed`), in one pass over a first argument that is a string with more arguments after it, as Node scans
  it. `%d` converts with `Number`, as Node does, where the standard uses `parseInt`. `%o` prints with `util.inspect`'s
  `showHidden`, `showProxy` and depth 4: non-enumerable keys in brackets and a proxy as `Proxy [ target, handler ]`,
  read without a trap. `assert` joins `Assertion failed:` and a space to a first datum that is a string and formats the result,
  as the standard asks; `timeLog` prints its data after the elapsed time without specifiers, as Node does; `dir` and
  `table` stay as they were.
- **No specifier runs the value's code.** A conversion is applied only as far as the built-ins alone give it, each
  found as a data property on the value's chain and answering from the value's internal slot: `Number.prototype`'s,
  `String.prototype`'s, `Boolean.prototype`'s, `BigInt.prototype`'s, `Symbol.prototype`'s and `Date.prototype`'s
  `valueOf` and `toString`, `Object.prototype.toString`, `Error.prototype.toString`, `Array.prototype.toString` with
  the built-in `join` (an array's elements converted the same way, a hole read from a data property its prototype chain
  holds there, a typed array's joined), `Function.prototype.toString`, `RegExp.prototype.toString` while each read it
  makes (`source`, `flags` and, through the built-in `flags` getter, each flag) finds a data property, a primitive
  other than a symbol for `source` and `flags`, or the built-in getter of a regular expression,
  and the `toString` of `URL` and `URLSearchParams`. A proxy converts as its target would through the built-ins that
  need no internal slot of the receiver. Wherever the conversion would call anything else, `%s` prints the object as
  the console prints it one level deep, and `%d`, `%i` and `%f` print `NaN`. Because no specifier may run the
  value's code, they also print so for a value whose conversion would in fact have run none, wherever telling the
  two apart would mean following the conversion further than the built-ins listed here. Node's choice between
  `String` and `util.inspect` for `%s` is made the same way, from data properties.
- **A conversion that would throw does not raise**: `%d` of `Object.create(null)` and `%d`, `%i` and `%f` of a
  boxed symbol print `NaN`, and `%s` of a function whose prototype is `null` prints the function, where Node throws a
  `TypeError` out of `console.log`. An array nested deeper than the
  stack allows still raises a `RangeError` under `%d`, `%i` and `%f`, and under `%s` when Node converts it with
  `String` (its first `toString` sits on a script's own prototype), as in Node; `%s` of a plain array prints it one
  level deep.
- **An object prints after its class's name, as Node 24's `util.inspect` names it**, found from data properties
  alone: the `name` of the first `constructor` data property up the chain that holds a function whose `prototype`
  is on the object's chain, checked as `OrdinaryHasInstance` would check it, and stopped by a script's own
  `Symbol.hasInstance` or a proxy; a `Symbol.toStringTag` data property, or a built-in getter answered from the
  object's slot; and, for an object without a class, V8's own name for its kind (`[Map(0): null prototype] {}`,
  `[Object: null prototype] [NP] {}`), with a prototype that has none printed in angle brackets. Web platform
  interface objects, which are proxies here, are read as their targets, so `File` and a class that extends one keep
  their own names.
- **The engine reports what the name needs from the object's internal slots** (`ownKeyKinds`): a promise, a Map
  or Set iterator and an object of a host class have slots of their own, a promise is printed by its state and
  result, and an iterator by what is left in it, read without stepping it (`iteratorEntries`). A `URL`,
  `URLSearchParams` and `Headers` print as Node's own inspectors print them, from their internal state, through a
  view their prelude registers with the console when it builds the class (`shared.consoleView`). A URL's view shows
  the `searchParams` a script has already read, or else one parsed from its query, so printing a URL does not make
  the one its getter keeps.
- **`%j` is not supported** and prints as written: Node's `%j` is `JSON.stringify`, which calls `toJSON` and every
  getter.

Not chosen:

- **Node's call of an object's own `toString` for `%s`.** `%s` of `{ toString() { return "own"; } }` prints
  `{ toString: [Function: toString] }` here and `own` in Node; an instance of a class that defines `toString` prints
  its console form. A script that wants the text can pass `String(value)`.
- **The standard's `parseInt` for `%d`.** Node's `Number` keeps a fraction (`%d` of `42.9` is `42.9`), and the other
  printed forms already follow Node.
- **Calling a `Symbol.toStringTag` getter, a `constructor` accessor or a class's own `name` getter**, as Node does.
  The tag a getter would give is left out (`Tagged {}` where Node prints `Tagged [Tg] {}`), and a class whose `name`
  is an accessor prints by the name of the next class up the chain that has a data `name`.
- **A script's own `Symbol.hasInstance`, which Node's `instanceof` calls.** A class whose `Symbol.hasInstance` is
  its own does not name its instances: `class O { static [Symbol.hasInstance]() { return true; } }` gives `O {}` in
  Node and `{}` here.
- **A class `name` that is not a string.** Node prints `String(name)` (`5 {}` for `class A { static name = 5 }`);
  here such a class names nothing, and the next class up the chain names the object.
- **V8's name for an instance whose prototype was set to null.** V8 keeps the class that made an object in its map
  (`[A: null prototype] { x: 1 }`); nothing left on the object records it here, so it prints as
  `[Object: null prototype] { x: 1 }`. Of the built-in kinds, a weak collection, a `WeakRef`, a
  `FinalizationRegistry` and a Map or Set iterator keep their kind's name, as in V8 (`WeakSet <…>`,
  `[MapIterator: null prototype]`); an array, string or regular-expression iterator, a generator and an iterator
  helper print as `Object`, where V8 names them (`StringIterator <…>`).
- **Dropping a `URL`'s, `URLSearchParams`'s or `Headers`'s form once its prototype is replaced.** The form is
  chosen by the object's internal state, so it still lists its fields: `URL { href: … }` for a URL whose prototype
  is `null`, where Node prints `[URL: null prototype] {}`, and `K { href: … }` for one given a class's prototype,
  where Node prints `K {}`.
- **A `constructor` that is a bound function.** `instanceof` asks a bound function's target, which no data property
  gives, so `A.prototype.constructor = A.bind(null)` makes `new A()` print by the next name up the chain
  (`{ x: 1 }`), where Node prints `bound A { x: 1 }`; a bound function given a `prototype` property of its own
  is read by that property, which `instanceof` does not ask.
- **Renaming an error whose prototype was replaced.** Its header is its own name and message, as before:
  `RangeError: r` where Node prints `RangeError <[Object: null prototype] {}>: r`, and `[RangeError: null prototype]: r`
  where Node prints `[Error: null prototype]: r`.
- **Following `Array.prototype.toString` for an object that is not an array.** `%d` of `Object.create(Array.prototype)`
  prints `NaN`, where Node joins its missing elements to `''` and prints `0`.
- **Exhausting the iterator a preview shows.** Node's preview of a Map or Set iterator leaves it at its end; here
  printing does not change the value (ADR 0331), so after `console.log(it)` and `map.set(5, 5)`, `it.next()` still
  gives `{ value: 5, done: false }` where Node gives `{ value: undefined, done: true }`.
- **`Headers` names in the case they were first given in.** A `Headers` stores names lowercased; Node keeps the
  first-given case for printing. It prints `{ 'b-x': '2' }` where Node prints `{ 'B-x': '2' }`.
- **Node's other inspectors.** A `Blob` or `File` prints its name without the `size`, `type`, `name` and
  `lastModified` Node's own inspector lists, and `%o` of a `WeakMap` or `WeakSet` prints `<items unknown>` where V8
  previews the entries. `%o` of a `URL` leaves out the `Symbol(context): URLContext {…}` entry Node's inspector
  adds under `showHidden`. `Object.create(Error.prototype)`, which has no error data, prints as an object (`Error {}`),
  where Node prints `[Error]`.
- **Calling `Intl.Locale`'s and Temporal's `toString` for `%s`, as Node's rule would.** Their classes are built on
  first use (ADR 0269) and give the console no hold on their original methods, so a script's replacement could not be
  told from them; `%s` prints them as the console does.

## Consequences

- `console.log("%s", value)` of an object whose class has a `toString` of its own prints differently from Node, and
  so do `%d`, `%i` and `%f` of an object with its own `valueOf`.
- `console.assert(false, 5)` prints `Assertion failed 5`, where it printed `Assertion failed: 5`.
- A first argument without a `%` costs one `indexOf`; the arguments print as before.
- `console.log` of an object prints its class's name, so output that captured the old forms changes: `--log`,
  `TGocciaEngine.OnConsole` and the test runner's captured console all receive the new text. Test-assertion
  messages and snapshots keep their own forms. `console.log(expect.any(Number))` prints the test library's class,
  `AsymmetricMatcher {}`; under Node, Vitest's matchers print their own classes and fields.
- `%o` lists a built-in prototype's or namespace's properties as this engine defines them, which differ from V8's
  in places (for example `Math` and `Intl`), and a V8 error's `stack` accessor is a data property here.
- `tests/built-ins/console/class-names.js` checks that naming a value runs no accessor, `Symbol.hasInstance` or
  trap, and `scripts/test-cli.ts` pins the names against Node 24's.
- `tests/built-ins/console/format-specifiers.js` checks that no specifier runs a getter, trap or conversion of the
  value's under any of the methods, and `scripts/test-cli.ts` pins what each prints against Node 24's.
