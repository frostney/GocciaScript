# An enum declaration defines its members on the enum itself

**Date:** 2026-12-10
**Area:** `engine`, `compiler`
**Related:** [#2925](https://github.com/frostney/GocciaScript/issues/2925), [Language: Enum Declarations](../language.md#enum-declarations-stage-1), [Value system: Enums](../value-system.md#enums), [ADR 0213](0213-preludes-define-data-properties-in-one-instruction.md)

## Context

The [enum proposal](https://github.com/tc39/proposal-enum) is at Stage 1 and has no specification text. Its README
says three things about the object a declaration makes and gives one sketch of an implementation, for
`enum E { A = 1, B = 2, C = A | E.B }` (the iterator's body, which yields one `[name, value]` entry per member, is
shortened here):

> An _enum object_ is an ordinary object whose \[\[Prototype]] is `null`. Each enum member defines a property on the
> _enum object_.
>
> Enum members are \[\[Writable]]: `false` and \[\[Configurable]]: `false`.
>
> An _IdentifierReference_ in an enum member initializer may refer to the name of a prior declaration, and to the enum
> itself (much like a `class`).

```js
let E = (() => {
  let E = Object.create(null), A, B, C;
  Object.defineProperty(E, "A", { value: A = 1 });
  Object.defineProperty(E, "B", { value: B = 2 });
  Object.defineProperty(E, "C", { value: C = A | E.B });
  Object.defineProperty(E, Symbol.iterator, { value: function* () { /* one entry per member */ } });
  Object.defineProperty(E, Symbol.toStringTag, { value: "E" });
  Object.preventExtensions(E);
  return E;
})();
```

Until this decision a declaration defined its members on a scratch object, an ordinary object that inherits from
`Object.prototype`, with the define a class field uses (`opDefField`: writable, enumerable, configurable). The enum's
name inside the initializers referred to that scratch object. The `enumFinalize` helper then made the enum, a second
object with a null prototype, and copied each member to it as a non-writable, non-configurable property.

So inside an initializer the name was not "the enum itself"
([#2925](https://github.com/frostney/GocciaScript/issues/2925)):

| Program | Before |
|---|---|
| `enum E { A = 1, B = (E.A = 5, 2) }` | no error; `A` is 5 |
| `Object.getOwnPropertyDescriptor(E, "A")` in `B`'s initializer | writable and configurable |
| `enum E { A = 1, B = (delete E.A, 2) }` | the delete succeeds; the helper then throws its own `TypeError` |
| `enum E { A = (E.Z = 9, 1) }` | `Z` is dropped |
| `typeof E.toString` in an initializer | `"function"`, from `Object.prototype` |
| `enum E { A = (k = E, 1) }`, then `k === E` | `false` |

The proposal leaves four points open that an implementation has to settle:

1. The sketch passes `{ value }` to `Object.defineProperty`. On a name the object does not have, that makes the
   member non-writable, non-configurable and non-enumerable. On a property an initializer already made under the name,
   it changes the value and keeps the property's other attributes, so a member could stay writable and configurable,
   against the README's sentence on members.
2. The README restricts a member's value to some types and says no time for the check; the sketch has none.
3. The sketch's object is extensible until its last line, so an initializer can add a property that is no member.
4. The sketch's object is an ordinary one, so an initializer can change its prototype.

## Decision

**The enum object is made first, with a null prototype, and the enum's name refers to it inside the initializers.**
A reference an initializer keeps is the finished enum, and the name finds nothing of `Object.prototype`.

**Each member is defined on that object when its initializer has finished, with a whole descriptor: not writable,
enumerable, not configurable.** The compiler emits one instruction for it, `opDefEnumMember`, which is
DefinePropertyOrThrow with that descriptor. It follows the README's sentence on members and not the sketch's
`{ value }`:

- A name the object does not have is added; a `TypeError` when an initializer froze or sealed the object or prevented
  its extension.
- A configurable property an initializer made under the name is replaced by the member, whatever it was.
- A non-configurable one goes through the object's \[\[DefineOwnProperty]] like any redefinition: an enumerable data
  property that is still writable takes the member's value and becomes read-only, and one that already is that member
  stays. Any other (an accessor, a non-enumerable property, a read-only one of another value) is a `TypeError`.
- Redefining a property the object has does not ask whether the object is extensible; only adding a name does.
- From then on a later initializer's assignment, `delete` or redefinition of the member throws a `TypeError`, as it
  does on the finished enum.

Members were enumerable before this decision and stay so, as the members of a TypeScript enum are. The sketch's
descriptor adds a member as a non-enumerable property, which would hide it from `Object.keys`, `Object.entries` and
object spread; the README names only \[\[Writable]] and \[\[Configurable]].

**The helper finishes the same object.** `enumFinalize` checks each member's value (Number, String or Symbol), defines
`Symbol.iterator` and `Symbol.toStringTag` and prevents extensions. It no longer makes or copies an object. The value
check stays where it was, after every initializer has run: the proposal gives it no time, and the issue is not about
it.

**Until its last step the object is an ordinary extensible object, as in the sketch.** A property an initializer adds
through the name stays an own property of the finished enum; it is no member, is not iterated, and leaves the enum
not frozen while it is writable or configurable (`E.Z = 9` does; `Object.defineProperty(E, "Z", { value: 9 })` does
not). A prototype an initializer sets stays. The README's sentence that an enum object's \[\[Prototype]] is
`null` is read as how the object is made, which is all the sketch does for it (`Object.create(null)`); neither the
sketch nor the README makes that prototype unchangeable.

The bytecode format becomes version 205: `opDefEnumMember` is a new instruction, and `INTRINSIC_ENUM_FINALIZE` now
takes the enum object where it took the scratch object.

Other ways were weighed:

- **Keep the scratch object and the copy.** It cannot give a kept reference that is the enum, and every row of the
  table above follows from it.
- **Bind the name to the final object, define members as class fields are defined, and lock them at the end.** A
  member would stay writable and deletable while later initializers run, against the README's sentence on members.
- **Pass only `{ value }`, as the sketch does.** See point 1: a member made over an initializer's own property would
  keep that property's attributes, so it could stay writable and configurable, and every member added as a new
  property would be non-enumerable, which changes `Object.keys`, `Object.entries` and spread for every enum in
  existing code.
- **Remove what an initializer added, or freeze the enum at the end.** Neither is in the sketch or the README.
  Removing would make a property vanish that a program set and can still read through a kept reference; freezing
  would keep it and make it read-only, which the program did not ask for.
- **Set the prototype back to `null` at the end, or make it unchangeable.** The README's object is an ordinary
  object, whose prototype can be set while it is extensible, and the sketch has no such step.

## Consequences

- `enum E { A = 1, B = (E.A = 5, 2) }` throws a `TypeError` at the assignment, and so does `delete E.A` there. The
  helper's message "Enum member 'A' was deleted before the enum was made" is gone: a member cannot be deleted.
- A property an initializer adds through the name is kept, where it was dropped, and while that property is
  writable or configurable the enum is not frozen (`Object.isFrozen` is `false`; it is still not extensible).
- `Object.setPrototypeOf(E, p)` in an initializer leaves `p` as the finished enum's prototype, where the helper used
  to make the enum with a null prototype whatever the scratch object's was.
- `typeof E.toString` in an initializer is `"undefined"`, and code there that relied on an inherited method of the
  scratch object (`E.hasOwnProperty("A")`) now throws; `Object.hasOwn(E, "A")` works.
- A `.gbc` file of version 204 is refused and has to be compiled again.
- A declaration costs less, since nothing is copied. On macOS arm64, as medians of ten runs, a three-member enum
  declared 200,000 times took 586 ms before and 302 ms after; a 2,000-member enum declared once took 1.29 ms before
  and 0.38 ms after.
- `opDefEnumMember` shares `opDefField`'s cached add transition in the interpreter and in the baseline JIT's helper,
  for an enum that is no object's prototype yet. On an enum an initializer already made a prototype
  (`Object.create(E)`), a read-only member has to tell the caches that hold an add transition for the objects below
  it, which the uncached define does. The optimizing tier does not take the instruction. Wherever it runs, it checks
  that its receiver is an object, since a bytecode file can put anything in the register. In code read from a
  bytecode file it also never takes or fills the cache: the cached transition is right only for the object the
  declaration made and a cache no other instruction uses, and a file can put a function of the cached shape in the
  register or point a class field's define at the same cache.
- The value check and the list of allowed value types are as before: Number, String and Symbol. The README also
  allows a BigInt, which is still refused ([#2930](https://github.com/frostney/GocciaScript/issues/2930)).
