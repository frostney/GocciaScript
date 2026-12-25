# Printing a value calls none of its getters or traps, and console.log prints it as Node 24 does

**Date:** 2026-12-24
**Area:** `console`, `testing`
**Refines:** [ADR 0287](0287-a-failure-message-prints-an-error-by-name-message-and-what-equality-compares.md), which
read an error's parts in a failure message through their getters, and
[ADR 0330](0330-a-failure-message-prints-a-function-by-its-own-name-and-kind.md), which read a proxied function's
name through its trap. The rest of both stands.
**Related:** [#2834](https://github.com/frostney/GocciaScript/issues/2834),
[#3448](https://github.com/frostney/GocciaScript/issues/3448),
[#3449](https://github.com/frostney/GocciaScript/issues/3449),
[#3263](https://github.com/frostney/GocciaScript/issues/3263),
[Built-ins: Console](../built-ins.md#console)

## Context

`prelude/console.js` prints a value in two forms: the console form, for `console.log` and the other console
methods, and the display form, for a failed assertion's message in the test library. Both read every enumerable
getter of an object and every trap of a Proxy, so printing a value ran its code: a lazy field was computed, and a
getter or trap that throws ended `console.log` or replaced an assertion's message with its own error
(`expect({}).toBe(URL.prototype)` reported `TypeError: URL href getter: not a URL`). The console form also printed a
`Date`, a `RegExp` and a boxed primitive as `{}`, an array's holes as `undefined`, a key such as `"a b"` without
quotes, and a cycle again and again until the depth limit.

Node 24's `util.inspect` prints an accessor as `[Getter]`, `[Setter]` or `[Getter/Setter]` without calling it and a
proxy as its target. Vitest 4.1.10, the release the differential check pins, calls every getter and trap while it
prints a message, so a getter that throws raises its error in place of the assertion's, and it prints a date as its
ISO text, a boxed primitive as its value, a hole as `undefined` and a cycle as `[Circular]`.

## Decision

- **Printing calls no getter, setter or Proxy trap, in either form.** An own accessor prints as Node prints it, a
  proxy as its innermost target and a revoked one as `<Revoked Proxy>`. What `console.js` needs to know of an object
  it learns from the host without running code: whether it is a proxy and its target, whether it may have an accessor
  (only then is each property read from its descriptor), which internal slot it has, and how many of an array's first
  elements are held densely. An error's `name`, `message`, `stack`, `cause` and `errors`, a function's `name` and its
  `Symbol.toStringTag`, and the tag Object.prototype.toString gives, are read as data properties along the prototype
  chain; an accessor there counts as none, and a proxy or a module namespace ends the walk. A `DOMException`'s `name`
  and `message`, which are getters on its prototype, are read from the exception's internal slots instead, without
  calling them. The test library reads the `Name: message` of a thrown object that is not an error, and the
  constructor `.toBeInstanceOf()` names a subject by, the same way. One read outside the printer still calls code: a
  matcher's sample, which the test library reads to name the matcher, and prints the matcher by its name alone when
  that throws.
- **The console form prints what Node 24 prints** for a `Date`, a `RegExp` and a boxed primitive (by its internal
  slot, not its prototype, then its own enumerable properties in braces), for holes (`<1 empty item>`, runs counted),
  for a key that is not an identifier of ASCII letters, digits and underscores (in quotes, `['__proto__']` for an own
  `__proto__`), for a nested string (escaped and quoted as Node quotes it), and for a cycle: an object met again
  inside itself prints `[Circular *N]` and the outer object `<ref *N>`. The cycle check comes before the depth's, as
  in Node; an object met twice but not inside itself prints twice. The depth and width printing stops at stay as
  they were.
- **The display form keeps its other forms.** A failure message prints a date, a regular expression and a boxed
  primitive as an object, a hole as `undefined`, a key without quotes, a nested string quoted but not escaped, and a
  cycle until the depth limit, as before; the issues that asked for Node's forms left the message out of scope.

Not chosen:

- **Vitest's reading of getters and traps in a failure message.** It runs script code to build a message and can
  replace the assertion's message with a getter's error, which is what #2834 asked to end. #3263 asks for those reads
  so that an assertion throws where Vitest's does; a matcher can still make them itself, apart from printing.
- **Calling an error's `name` getter to name it.** An error class that defines `name` with a getter prints `Error` in
  a failure message, and `console.log` prints its stack, which the engine wrote when the error was made.
- **Node's prototype-based tests.** Node prints an object as an array only when it has `Symbol.iterator`, and as an
  error when `Error.prototype` is on its chain, reading both through getters; a proxied array whose first element is
  `null` prints as `<Revoked Proxy>`, and a proxy of a proxy has its `get` trap called. The internal slot decides
  here.

## Consequences

- A getter's value no longer shows in a printed value or a failure message: `{ x: [Getter] }` where `{ x: 1 }` was
  printed, and `expect(o).toEqual(p)` for two objects that differ in a getter's value prints alike.
- A `test.each` title that prints a row holding an accessor changes with it (`title { x: [Getter] }`), and so does
  the key of an external snapshot stored under that title; the snapshot's own text does not change.
- `console.table`, which prints its argument as `console.log` does, no longer reads a getter either, where Node's
  table reads each cell.
- A proxied array prints its named and symbol keys after its elements, and a proxied function its kind
  (`[AsyncFunction af]`) and name, read from the target.
- A nested string with a line break prints on one line (`'a\nb'`), so `console.log` of a container breaks lines only
  for an error's stack.
- `tests/built-ins/console/` counts every getter and trap each printing method runs (none), and `scripts/test-cli.ts`
  pins the printed forms against Node 24's.
