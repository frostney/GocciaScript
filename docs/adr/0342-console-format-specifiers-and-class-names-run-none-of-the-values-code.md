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
  the built-in `join` (an array's elements converted the same way, a typed array's joined), `Function.prototype.toString`,
  and the `toString` of `URL` and `URLSearchParams`. A proxy converts as its target would through the built-ins that
  need no internal slot of the receiver. Wherever the conversion would call anything else, `%s` prints the object as
  the console prints it one level deep, and `%d`, `%i` and `%f` print `NaN`. Node's choice between `String` and
  `util.inspect` for `%s` is made the same way, from data properties.
- **A conversion that would throw does not raise**: `%d` of `Object.create(null)` prints `NaN` and `%s` of a boxed
  symbol its console form, where Node throws a `TypeError` out of `console.log`.
- **`%j` is not supported** and prints as written: Node's `%j` is `JSON.stringify`, which calls `toJSON` and every
  getter.

Not chosen:

- **Node's call of an object's own `toString` for `%s`.** `%s` of `{ toString() { return "own"; } }` prints
  `{ toString: [Function: toString] }` here and `own` in Node; an instance of a class that defines `toString` prints
  its console form. A script that wants the text can pass `String(value)`.
- **The standard's `parseInt` for `%d`.** Node's `Number` keeps a fraction (`%d` of `42.9` is `42.9`), and the other
  printed forms already follow Node.
- **Calling `Intl.Locale`'s and Temporal's `toString` for `%s`, as Node's rule would.** Their classes are built on
  first use (ADR 0269) and give the console no hold on their original methods, so a script's replacement could not be
  told from them; `%s` prints them as the console does.

## Consequences

- `console.log("%s", value)` of an object whose class has a `toString` of its own prints differently from Node, and
  so do `%d`, `%i` and `%f` of an object with its own `valueOf`.
- `console.assert(false, 5)` prints `Assertion failed 5`, where it printed `Assertion failed: 5`.
- A first argument without a `%` costs one `indexOf`; the arguments print as before.
- `tests/built-ins/console/format-specifiers.js` checks that no specifier runs a getter, trap or conversion of the
  value's under any of the methods, and `scripts/test-cli.ts` pins what each prints against Node 24's.
