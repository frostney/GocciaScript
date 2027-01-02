# Value System

*For contributors working on the runtime — type coercion, property access, or adding new value types.*

## Executive Summary

- **One 64-bit `TValue`** — Every JavaScript value is a NaN-boxed `QWord` (`Goccia.Core`): doubles as themselves, int32s, five special constants and heap pointers under their own tags. Numbers never allocate.
- **Heap cells, not classes** — Strings, symbols, BigInts, accessors, value arrays, upvalues and objects are cells with an 8-byte header (`TCellHeader`). There is no class hierarchy: an object is one record, `TObj`, and its `OKind` byte says which exotic or built-in behaviour applies.
- **Shapes** — An object's property keys, attributes and prototype live in its shape (`TShape`), shared through a transition tree; values live in the object's slots. Inline caches key on the shape.
- **Spec operations as routines** — Property access (`GetV`, `SetV`, `GetFromObject`), conversions (`ToPrimitiveHint`, `ToNumberV`, `ToStringV`, `ToPropKey`) and the descriptor-level internal methods (`Goccia.ObjModel`) are plain functions that return `False` with the exception in `Pending`.
- **Per-realm intrinsics** — Built-in prototypes are threadvars of the running realm (`ObjectProto`, `ArrayProto`, ...), swapped by `SwitchRealm`; they belong to the thread's current engine.

The value system is the foundation of GocciaScript's runtime. [Engine design](engine/design.md) gives the short version; this page is the contributor's reference for how values, objects and conversions work in `source/engine`.

## Value Representation

`TValue` is a `QWord` (`Goccia.Core`). Values below `DOUBLE_LIMIT` (`$FFF9 0000 0000 0000`) are IEEE 754 doubles stored as their bits. Above it the top 16 bits are a tag:

| Tag (top 16 bits) | Constant | Payload | Holds |
|-------------------|----------|---------|-------|
| below `$FFF9` | — | the double's bits | Numbers that are not small integers, NaN (canonical), `-0` |
| `$FFF9` | `TAG_INT` | low 32 bits | Numbers that are int32 values |
| `$FFFA` | `TAG_SPECIAL` | 0 to 4 | `VUndefined`, `VNull`, `VFalse`, `VTrue`, `VHole` |
| `$FFFB` | `TAG_PTR` | 48-bit address | a heap cell |

`VHole` is the array hole: it never reaches script code. Reads of a hole see `undefined` or continue on the prototype chain.

The helpers in `Goccia.Core` test and build values without allocating: `IsDouble`, `IsInt`, `IsNumber`, `IsPtr`, `IsString`, `IsObject`, `IsNullish`, `IsCallable`, `MkInt`, `MkDouble`, `MkNumber`, `MkBool`, `MkPtr`, `NumOf`, `IntOf`, `ObjOf`, `StrOf`. `Goccia.BigIntV` adds `IsBigInt`.

### Number Representation

A Number (ES2026 §6.1.6.1) is either an int32 tag or a double. `MkNumber` picks the int32 form for any integral value in int32 range except `-0`, which keeps its sign bit as a double, so `Object.is(-0, 0)` compares different bits. Arithmetic results go through `MkArith`, and `MkDouble` canonicalizes every NaN to `CANON_NAN` (`$7FF8 0000 0000 0000`): the negative NaN space above `$FFF9` belongs to the tags, so no other NaN bit pattern may appear as a value. `NumOf` reads either form as a `Double`.

Rules that follow:

- **Compare numbers by value, not bits.** `1` may be an int32 or a double `1.0` depending on how it was made. `StrictEquals` and `SameValueV` compare through `NumOf`; only the dispatch loop's fast path compares raw bits first.
- **Negative zero is a double.** Test for it on the double's sign bit, not with `= 0`, which is true for both zeros.
- **NaN is one value.** Since every NaN is canonical, `V = CANON_NAN` is a valid NaN test for a value; for a computed `Double` use `Math.IsNaN`.

The old engine's number designs are recorded in [ADR 0001](adr/0001-number-dual-representation.md) and [ADR 0016](adr/0016-ieee-754-number-representation.md).

### Undefined, Null, Booleans

`VUndefined`, `VNull`, `VFalse` and `VTrue` are constants: identity is equality. `MkBool` maps a Pascal `Boolean`.

### Strings and Atoms

A string is a `ckString` cell (`TStr`): length, a cached hash and UTF-16 code units, so `length` and indexing follow ECMAScript's code-unit semantics. Concatenations of 256 or more characters build views on a growable `ckStrBuf` buffer (`ConcatStrings`), so that a loop of `s += x` appends in place and a loop of `s = x + s` prepends in place ([ADR 0369](adr/0369-a-concatenation-buffer-keeps-room-at-both-ends.md) has how the buffer keeps room at both ends). A concatenation longer than 536,870,888 code units, V8's longest string, is a `RangeError: Invalid string length` before anything is reserved or allocated, as `repeat`'s is. A substring of 32 or more characters of a flat string or of a slice of one shares its characters (`SubString`, `cfSlice`), and one of a string in a concatenation buffer is a copy, so that a short piece kept does not keep the whole buffer alive. A concatenation's new buffer, a substring's copy and a string a native builds outside the heap and copies in are reserved against the memory limit before they are made ([Garbage collector](garbage-collector.md#gated-growth-points)). `NewString`, `StrFromUnicode` and `StrToUnicode` convert to and from Pascal strings.

Property keys are atoms: interned `TStr` records outside the collected heap, compared by pointer. `AtomOf` interns Pascal text, `Atomize` a string cell, `IntAtom` an integer's decimal text. Keys no source text can name are key atoms (`NewKeyAtom`) told apart by `Hdr.Extra`: `kfSymbol` for a symbol's key, `kfPrivate` for a class's private name, `kfInternal` for an engine slot, and `kfBuiltinSlot` for a key that stands for a built-in's internal slot: beside `kfPrivate` for a prelude class's private name (below), beside `kfInternal` for the key that brands an object native code made, such as a `ShadowRealm`, an FFI object or a module source ([ADR 0297](adr/0297-structured-clone-refuses-a-native-object-by-its-branding-internal-key.md)).

### Symbols

A symbol is a `ckSymbol` cell allocated as a permanent cell (`cfPermanent`): it never moves, so collections hash it by address. It holds its description and its key atom; `SymKey` returns that key, under which objects store symbol-keyed properties in the same shape as string keys. A shape finds a key atom by identity, through a hash made from its number among the engine's key atoms, not from its description (`NextKeyAtomHash` in `Goccia.Core`), so symbols with one description, or a private name of a class evaluated many times, spread over a shape's tables, and the hash depends only on the order the keys are made in. The well-known symbols are made once and shared by every realm. `Symbol.for` keeps its registry in a plain object (`Goccia.Builtins3`), so the collector sees the registered symbols.

Coercion follows ECMA-262: `ToBool` is `true`; `ToNumberV` throws `TypeError` ("Cannot convert a Symbol value to a number"); `ToStringV` throws `TypeError` ("Cannot convert a Symbol value to a string"), so template literals, `+` with a string and other implicit conversions throw. `String(symbol)` and `symbol.toString()` return `"Symbol(description)"`; `typeof` is `"symbol"`. `Object(symbol)` makes an `okSymbolObj` wrapper whose `Aux1` is the symbol.

A registered symbol (`Symbol.for`) cannot be held weakly (ES2026 §9.13 CanBeHeldWeakly); other symbols can be WeakMap keys and WeakRef targets.

### BigInt

A BigInt is a `ckBigInt` cell (`TBigCell` in `Goccia.BigIntV`): a sign and 32-bit limbs. Arithmetic converts to Goccia's `TBigInteger` and back (`BigToValue`, `ValueToBig`). Map and Set keys compare BigInts by value. `Object(1n)` is an `okPlain` object with the BigInt in `Aux1` and `BigInt.prototype` as its prototype.

## Heap Cells

Every heap value starts with a `TCellHeader`: size, kind, flags and a kind-specific `Extra` word.

| Kind | Record | Used for |
|------|--------|----------|
| `ckString` | `TStr` | strings, atoms |
| `ckStrBuf` | `TStrBuf` | the growable buffer behind concatenation views |
| `ckValueArray` | `TValueArray` | array elements, overflow slots, internal lists |
| `ckUpval` | `TUpval` | a captured variable (open on the stack or closed) |
| `ckAccessor` | `TAccessor` | the getter and setter pair of an accessor property |
| `ckObject` | `TObj` | every object |
| `ckSymbol` | — | symbols (permanent) |
| `ckBigInt` | `TBigCell` | BigInts (`Goccia.BigIntV`) |
| `ckBytes` | `TBytesCell` | an ArrayBuffer's bytes (`Goccia.Typed`) |

How cells are allocated, moved and freed is in [Garbage Collector](garbage-collector.md) and [Engine design § Heap and GC](engine/design.md#heap-and-gc). The rules that matter to code that handles values are in [GC Integration](#gc-integration).

## Objects

An object is a `TObj`:

| Field | Meaning |
|-------|---------|
| `Shape` | keys, attributes and prototype (`TShape`) |
| `Elements` | dense indexed storage (`TValueArray`), or nil |
| `Overflow` | property slots past the inline ones |
| `Native` | a pointer the collector does not trace: a function template, a native routine, a SharedArrayBuffer block |
| `Aux1`, `Aux2` | two traced values for the kind's internal slots |
| `InlineCap` | the number of inline slots |
| `OKind` | the object kind |
| `OFlags` | flags; bit 8 means not extensible for every kind, and bit 64 (`ofElemGuard`) is set on an object with elements, an array or arguments object (`ofObjectBits` names both); the others depend on the kind (`KindFlags`) |
| `Pad` | 32 untraced bits (a function's realm and native data, a typed array's byte offset, a promise's state) |
| `Slots` | the inline property slots |

### Object Kinds

`OKind` selects the exotic and built-in behaviour. `Goccia.Core` declares the core kinds; units that own a built-in declare theirs.

| Kind | Declared in | Internal slots |
|------|-------------|----------------|
| `okPlain` | `Goccia.Core` | ordinary object (also a BigInt wrapper: `Aux1` the BigInt) |
| `okArray` | `Goccia.Core` | `Elements`; with `ofBigLen`, `Aux2` is the length |
| `okFunction` | `Goccia.Core` | bytecode closure: `Native` the `PFuncTemplate`, `Aux1` the home object, `Aux2` the upvalues |
| `okNative` | `Goccia.Core` | native function: `Native` the `TNativeFn`, `Pad` its realm and data |
| `okBound` | `Goccia.Core` | bound function: `Aux1` the target, `Aux2` `[this, args...]` |
| `okError` | `Goccia.Core` | an Error instance |
| `okBoolean`, `okNumber`, `okStringObj`, `okSymbolObj` | `Goccia.Core` | primitive wrappers: `Aux1` the primitive |
| `okArguments`, `okArgumentsOrd` | `Goccia.Core` | an arguments object, and one turned ordinary (`DemoteArguments`) |
| `okMap`, `okSet` | `Goccia.Core` | `Aux1` the entries, `Aux2` the hash index |
| `okIterator` | `Goccia.Core` | array, string, Map and Set iterators |
| `okGenerator` | `Goccia.Core` | a generator object |
| `okProxy` | `Goccia.Core` | `Aux1` the target, `Aux2` the handler |
| `okModuleNS` | `Goccia.Core` | module namespace: `Aux1` the [key, cell] pairs, sorted by key in code unit order (`NSLookup` searches them) |
| `okModCells` | `Goccia.Core` | a module's cell table (`%modcells`): `Aux1` its slots, each a cell or none yet, which only `opModGet`, `opMakeModCell` and `Goccia.Modules` reach. To JavaScript it is an empty object with a null prototype that cannot be extended |
| `okTypedArray`, `okArrayBuffer`, `okDataView` | `Goccia.Typed` | see [Binary Data](#binary-data) |
| `okRegExp` | `Goccia.RegExpV` | a RegExp |
| `okRegExpStrIter` | `Goccia.RegExpV` | a RegExp String Iterator: `Aux1` the matcher, `Aux2` the string, `Pad` the global, unicode and done flags |
| `okDate` | `Goccia.Date` | `Aux1` the time value |
| `okPromise` | `Goccia.Promise` | `Aux1` the result, `Aux2` the reactions, `Pad` the state |
| `okAsyncGen` | `Goccia.VM` | an async generator object |
| `okAsyncFromSync` | `Goccia.Promise` | an async-from-sync iterator |
| `okRawJSON` | `Goccia.JSON` | a `JSON.rawJSON` object |

Built-ins written as JavaScript preludes (WeakMap, WeakRef, Temporal, Intl, ...) have no kind of their own: their instances are ordinary objects whose internal slots are private fields.

### Shapes and Property Storage

A shape (`TShape`) maps each key to a slot index and attribute byte and names the object's prototype. Adding a property moves the object along a transition edge to a child shape (`ShapeAdd`, `AddProperty`); objects built the same way share shapes, which is what the inline caches key on. A shape with more than 8 transitions hashes them. An object that reaches 64 properties gets a private dictionary shape (`IsDict`), changed in place and retired by the major collection after its object dies ([Garbage Collector — Prototypes and Shapes](garbage-collector.md#prototypes-and-shapes)). Deleting a property (`DeleteProperty`) moves the object to the shape without it: its ancestor holding the keys before the deleted one, then that ancestor's transitions for the keys after it, so deleting the last key added goes back to the parent shape. Only the first four deletes in an object's line may add new transition shapes (`TShape.DeleteDepth`); otherwise the object becomes a dictionary, and a delete from a dictionary gives it a new identity that takes over its arrays ([ADR 0206](adr/0206-deletes-keep-shared-shapes-within-a-budget.md)). Changing a property's attributes (`ChangeFlags`) rebuilds the object's shape from its prototype's root shape (`RootShapeFor`).

Attribute bits (`Goccia.Core`):

| Flag | Meaning |
|------|---------|
| `pfWritable` | `[[Writable]]` |
| `pfEnumerable` | `[[Enumerable]]` |
| `pfConfigurable` | `[[Configurable]]` |
| `pfAccessor` | the slot holds a `ckAccessor` cell with the getter and setter |
| `pfDefault` | writable, enumerable, configurable: an assignment's new property |
| `pfHidden` | writable, configurable, not enumerable: built-in methods |

`GetSlot`, `SetSlot`, `GetOwnSlot` and `ShapeLookup` read the storage directly. `DefineOwn` defines or redefines a data property with given flags; it skips validation and is meant for building intrinsics.

### Arrays and Elements

An array (`okArray`) keeps its indexed values in `Elements`, up to `ArrayDenseMax` elements; holes are `VHole`. An index property that is not a default-attribute data property (an accessor, a read-only element) lives in the shape under its string key, with a hole in the elements, and the object gets the element guard (`ofElemGuard`) so element writes take the checked path. A length past the dense elements sets `ofBigLen` and keeps the length in `Aux2` (`ArrayLength`, `ArraySetLengthSparse`). A non-writable length sets `ofLenReadOnly`. This models the array exotic object of ES2026 §10.4.2.

### Property Order

`OwnPropertyKeysV` (`Goccia.ObjModel`) returns array-index keys in ascending order, then string keys in creation order, then symbols in creation order (ES2026 §10.1.11.1 OrdinaryOwnPropertyKeys). Shapes keep creation order; elements supply the indices. An arguments object's virtual `length` comes after its indices and before its shape's keys (`@@iterator`, `callee`, then what the script added), the order ES2026 §10.4.4.6 CreateUnmappedArgumentsObject and §10.4.4.7 CreateMappedArgumentsObject create them in. `DemoteArguments` keeps that order when a write makes the object ordinary: it rebuilds the shape from its prototype's root shape with the indices and `length` first and then the keys the shape held.

A function's `prototype` object is made on first use, but its key keeps the place it had when the function was created, right after `length` and `name`:

- `InsertFunctionPrototype` puts it there, ahead of properties added before the first use.
- Deleting `length` or `name` makes `prototype` first, so a `length` or `name` added again comes after it.

```js
const f = function () {};
f.foo = 1;
Reflect.ownKeys(f); // ["length", "name", "prototype", "foo"]
```

### Prototype Chain and Property Lookup

The prototype is part of the shape: `ProtoOf` reads `Shape^.Proto`, and `SetProto` moves the object to a shape under the new prototype's root shape. `GetFromObject` implements `[[Get]]` (ES2026 §10.1.8.1 OrdinaryGet) as a loop over the chain, so a long chain uses no native stack. At each object it:

1. hands a proxy to its `get` trap, a module namespace to its export lookup and a mapped arguments object to its parameter map;
2. answers a typed array's integer index from its elements (§10.4.5.4);
3. looks the key up in the shape and calls an accessor's getter with the original receiver;
4. answers the virtual properties (`length` of arrays, arguments objects and String objects, String indices) and dense elements, then makes a function's `prototype` if the function has one (`FunctionHasPrototype`) and it was never used;
5. continues at `Shape^.Proto`.

`GetV` adds the primitive receivers: a string answers `length` and indices itself, and every primitive continues at its wrapper prototype without allocating a wrapper. `GetElemV`, `SetV`, `SetElemV` and the strict forms (`SetVS`, `SetVT`) are the computed-key and `[[Set]]` counterparts; `HasPropertyV` is `[[HasProperty]]`. Compiled code reaches the same semantics through inline caches that record (shape, slot) for own properties and (receiver shape, holder, holder shape) for prototype hits ([Engine design § Objects](engine/design.md#objects)).

### Property Descriptors

`Goccia.ObjModel` implements the descriptor-level internal methods for ordinary objects and the exotic objects the engine models (arrays, String objects, typed arrays, proxies through their traps):

| Routine | Spec |
|---------|------|
| `GetOwnPropertyV` | `[[GetOwnProperty]]` |
| `DefineOwnPropertyV` | `[[DefineOwnProperty]]` with ValidateAndApplyPropertyDescriptor (ES2026 §10.1.6.3) |
| `DefinePropertyOrThrow` | DefinePropertyOrThrow |
| `ToPropertyDescriptor` | ES2026 §6.2.6.5 |
| `FromPropertyDescriptor` | ES2026 §6.2.6.4 |
| `SetIntegrityLevel`, `TestIntegrityLevel` | ES2026 §7.3.15, §7.3.16 |
| `PreventExtensionsV` | `[[PreventExtensions]]` |
| `OwnPropertyKeysV` | `[[OwnPropertyKeys]]` |

A descriptor is a `TPropDesc` record with a `Has*` flag per field, so "absent" and "false" stay distinct, and redefining an existing property keeps the attributes the new descriptor leaves out. `Object.defineProperty` and `Reflect.defineProperty` share this path. Because `Value`, `Get` and `Set_` are plain copies in the record, a caller that keeps a descriptor across an allocation roots those fields itself (as `ObjectDefineProperties` does), and `DefineOwnPropertyV` and its helpers root the fields they still read across any operation that can allocate or run script code.

`Object.freeze` and `Object.seal` call `SetIntegrityLevel`; `Object.isFrozen` and `Object.isSealed` call `TestIntegrityLevel`, which checks the object's actual state, so an object made non-extensible with only non-writable, non-configurable properties is frozen without `freeze`.

### Failed Writes and Deletes

`DeleteIfConfigurable` returns `False` for a non-configurable property. In strict code a `delete` that returns `false` throws `TypeError` (ES2026 §13.5.1.2), and a failed `[[Set]]` (a read-only property, a setter-less accessor, a non-extensible object) throws `TypeError` that names the reason: "Cannot add property 'b', object is not extensible", "Cannot assign to read only property 'a' of object", or "Cannot set property x of #<Object> which has only a getter" (the object named by its constructor, as V8 writes it, so GocciaRunner's suggestions match; the name is the `name` data property of the constructor, or, for the prelude's `DOMException`, `Blob` and `File`, whose interface objects are `Proxy` values, the name `nameProxy` recorded on that `Proxy`, so building it reads no accessor and runs no trap, and a script's own `Proxy` as `constructor` gives `Object`). A failed prototype write names its own reason too ("Cyclic `__proto__` value", "#<Object> is not extensible"). Non-strict code keeps the `false` result and the silent write: script source under `--compat-non-strict-mode` and, in every profile, the body of a function that the `Function` constructor or one of its generator and async counterparts made and the source given to `ShadowRealm.prototype.evaluate`, each unless it has a `"use strict"` directive ([Strictness Guarantees](language.md#strictness-guarantees)). All other code is strict, a module's own code always.

## Type Conversion

The conversions that may run JavaScript are in `Goccia.VM`; those that cannot are in `Goccia.Core`.

| Routine | Spec | Notes |
|---------|------|-------|
| `ToPrimitiveHint` | ES2026 §7.1.1 ToPrimitive | `TPrimHint` is `phDefault`, `phNumber` or `phString`; reads `Symbol.toPrimitive` first |
| `ToPrimitiveV` | ES2026 §7.1.1 | the string or number hint as a `Boolean` |
| `OrdinaryToPrimitive` | ES2026 §7.1.1.1 | `toString` then `valueOf` for the string hint, the reverse otherwise |
| `ToBool` | ES2026 §7.1.2 ToBoolean | never calls JavaScript |
| `ToNumberV` | ES2026 §7.1.4 ToNumber | throws for BigInt and Symbol |
| `PrimitiveToNumber` | ES2026 §7.1.4 | primitives only |
| `ToStringV` | ES2026 §7.1.17 ToString | throws for Symbol |
| `NumberToStr` | Number::toString | through the shared `Goccia.NumericText` unit |
| `ToObjectV` | ES2026 §7.1.18 ToObject | makes a wrapper; throws for `undefined` and `null` |
| `ToPropKey` | ES2026 §7.1.19 ToPropertyKey | returns the atom, or the symbol's key atom |
| `ToReadKey` | ES2026 §7.1.19, for a read | `ToPropKey` that makes no atom: `nil` when the text has none, is no array index, and no object the read asks sees a key by its text ([ADR 0389](adr/0389-a-read-of-a-key-no-object-holds-makes-no-atom.md)) |
| `ToBigIntV` | ToBigInt | |

`ToPrimitiveHint` probes `@@toPrimitive` with GetMethod: a callable one is called with the hint string and must return a primitive, a present non-callable one throws `TypeError`, and an absent one falls through to `OrdinaryToPrimitive`. Binary `+` and `==` pass `phDefault`.

Results of the common conversions:

| Value | ToBoolean | ToNumber | ToString |
|-------|-----------|----------|----------|
| `undefined` | `false` | `NaN` | `"undefined"` |
| `null` | `false` | `0` | `"null"` |
| `true` / `false` | — | `1` / `0` | `"true"` / `"false"` |
| `0`, `-0`, `NaN` | `false` | — | `"0"`, `"0"`, `"NaN"` |
| `""` | `false` | `0` | — |
| Symbol | `true` | `TypeError` | `TypeError` |
| BigInt | `false` for `0n` | `TypeError` | decimal digits |
| Object | `true` | ToPrimitive(number) | ToPrimitive(string) |

### Equality and `typeof`

- `StrictEquals` — ES2026 §7.2.14 IsStrictlyEqual: numbers by value (so `NaN !== NaN`, `0 === -0`), strings by content, BigInts by value, everything else by identity.
- `LooseEquals` — ES2026 §7.2.13 IsLooselyEqual, with conversions that may call JavaScript.
- `SameValueV` — ES2026 §7.2.9 SameValue (`Object.is`).
- SameValueZero (ES2026 §7.2.10) is what Map, Set and `includes` use.
- `TypeOfStr` — ES2026 §13.5.3 `typeof`: `"function"` for anything callable (bytecode, native and bound functions, callable proxies).

An object flagged `cfEmulatesUndefined` is the `[[IsHTMLDDA]]` object of ES2026 §B.3.6 (the conformance host's `$262.IsHTMLDDA`): `typeof` gives `"undefined"`, ToBoolean gives `false`, and it is loosely equal to `undefined` and `null`.

## Functions

| Kind | Made by | Call |
|------|---------|------|
| `okFunction` | the compiler's closures (functions, arrows, methods, generators, async functions, classes) | a bytecode frame; the `PFuncTemplate` flags (`IsArrow`, `IsClassCtor`, `IsDerived`, `IsMethod`, `IsGenerator`, `IsAsync`, `IsStrict`) select the behaviour |
| `okNative` | `NewNativeFunction`, `NewNativeFunctionData` | a Pascal `TNativeFn` |
| `okBound` | `Function.prototype.bind` | the target with the bound `this` and arguments prepended |

`length` and `name` are ordinary configurable shape properties (`FnShapeFor`). Which callables have a `prototype` and when it is made differs by kind:

- A function made by the `function` keyword, and a generator or async generator function or method, has its `prototype` object made on first use (`MakeFunctionPrototype`, through `FunctionPrototypeOf`), but the property is the function's own from the start, writable, not enumerable and not configurable: before then `[[GetOwnProperty]]`, `[[DefineOwnProperty]]` and the CreateDataPropertyOrThrow of a class field and of a prelude get it from `OwnVirtual`, which makes the object, while `[[HasProperty]]` (`HasPropertyV`, `InheritedHasV`) and `for-in` shadowing (`ForInOwnHas`) see it through `HasVirtualProp` without making the object. A shape alone therefore does not tell such a function's own properties apart from an ordinary object's, so the cached add transition of an assignment (`opSetProp`) or a class field's definition (`opDefField`) is taken only for an `okPlain` receiver, in every tier.
- A class constructor gets its `prototype` when the class is set up (`opClassSetup`), not writable, not enumerable and not configurable.
- An arrow function, a method, an async function, a bound function and a native function that is not a constructor have none.
- A native function given a `prototype` property while the intrinsics are built is a built-in constructor; that property is stored, not writable and not configurable.

### Native Functions

```pascal
TNativeFn = function(Args: PValue; Argc: Integer; var Result: TValue): Boolean;
```

`Args[0]` is `this` and `Args[1..Argc]` are the arguments; the slots live on the value stack, so they are rooted. The function writes `Result` and returns `True`, or returns `False` with the exception in `Pending` (see [Error Values](#error-values)). Under `new`, `CurNewTarget` holds new.target; otherwise it is `undefined`. `NewNativeFunctionData` stores a small integer in the function's `Pad`, which the native reads from `NativeData`, so one routine can serve several methods.

### `this` Binding

| Function form | `this` |
|---------------|--------|
| Ordinary function, method, class method | the call's receiver |
| Arrow function | the enclosing function's `this`, read through the upvalue `%this` |
| Async and generator forms | as the non-async, non-generator form |

Strict functions receive `undefined` for a call without a receiver. A non-strict function (one in script source with `--compat-non-strict-mode`, one that the `Function` constructor or one of its generator and async counterparts made, or one in source given to `ShadowRealm.prototype.evaluate`, in each case with no `"use strict"` directive covering it) gets the global object for an `undefined` or `null` receiver and a wrapper for a primitive one (ES2026 §10.2.1.2 OrdinaryCallBindThis).

### Classes and Private Names

A class constructor is an `okFunction` whose template has `IsClassCtor` (and `IsDerived` for `extends`). Methods are closures whose `Aux1` holds their home object (`opSetHome`), which `super` property lookups start from. The constructor's field initializer adds the private methods, then the fields in source order (public and private together); a base class runs it at construction, a derived class after `super()` returns. A public field is defined, not assigned (ES2026 §7.3.32 DefineField), so it never calls a setter of the same name, and it throws a `TypeError` where the receiver has a non-configurable own property of that name, a function's `prototype` among them.

A private name is a key atom with `kfPrivate`, made fresh each time a script's class is evaluated. A prelude's class gets names of its own at each evaluation within a realm too, but its Nth evaluation in any realm takes the names the Nth evaluation in the first realm made, so every realm's copy of a built-in checks the same internal slots (`XPrivateKeyAt` in `Goccia.VM`). A prelude that defines built-ins (`pkBuiltins`, `TPreludeKind` in `Goccia.Instructions`) also marks its names with `kfBuiltinSlot`, so `structuredClone` refuses an object holding one (`HasBuiltinSlot` in `Goccia.Core`); a prelude that is a module library's source (`pkLibrary`, such as `node:async_hooks` or `goccia:test`) does not, and its classes' instances clone as a script class's do. Private fields, methods and accessors are stored in the instance's shape under that key, so two classes' `#x` never collide and no string key reaches them. `PrivateGet` and `PrivateSet` (ES2026 §7.3.30, §7.3.31) look the key up and throw `TypeError` when the object lacks it; `#x in o` is a shape lookup.

### Enums

An `enum` declaration (TC39 proposal-enum, as GocciaScript has it) compiles to the proposal's desugaring: the enum object is made first with a null prototype, the enum's name refers to it inside the initializers, and each member is defined on it in order by `opDefEnumMember` (DefinePropertyOrThrow), a member without an initializer taking the previous member's value plus one (0 for the first), checked to be a Number when the compiler cannot see it is one ([ADR 0303](adr/0303-enum-members-without-an-initializer-count-up.md)), as an own data property, enumerable, non-writable and non-configurable from that moment (whatever its name, `__proto__` included, and whatever `Object.prototype` holds). The `enumFinalize` helper of the builtins5 prelude (`INTRINSIC_ENUM_FINALIZE`) then finishes that same object with the member names in declaration order: members restricted to Number, String, Symbol and BigInt values (`TypeError` otherwise; the declaration's own code checks each member the compiler cannot see is a Number or String first, after every initializer has run, so the error is at that member's initializer), a `Symbol.iterator` that yields `[name, value]` entries in declaration order (not the object's own-key order, which puts integer-like names first), `Symbol.toStringTag` set to the enum's name, and no further extension. [Enum Declarations](language.md#enum-declarations-stage-1) has the language's rules and [ADR 0271](adr/0271-an-enum-declaration-defines-its-members-on-the-enum-itself.md) the reasons.

## Collections

### Map and Set

`okMap` and `okSet` objects (`Goccia.Builtins`) keep their entries in insertion order in a value array in `Aux1`, as key and value pairs; a deleted entry's key becomes `VHole`, so iteration that is under way skips it. `Aux2` is an open-addressing hash index over the entries. Keys compare by SameValueZero. Numbers, strings and BigInts hash by value (a BigInt by its sign and limbs, `BigHash` in `Goccia.BigIntV`), symbols hash by their permanent address, and other objects by their address: since a minor collection can move a young object, an index that holds address-hashed keys is rebuilt after one, and until then a lookup scans the entries without allocating.

A delete leaves a hole, and once the holes outnumber the live entries in a list of at least 64 the map compacts: the live entries close up over the holes and the index is built again. ES2026 §24.1.5.1 CreateMapIterator and §24.2.6.1 CreateSetIterator define an iterator as an index into the one entry list, so compaction must not move an entry under an iterator that has not finished. A Map or Set iterator therefore holds the entry list it is in (`Aux2`) and its index there (`Native`). The first iterator over a list marks it with `MEL_ITERATED` in its `Hdr.Extra`. A marked list is not rewritten when it compacts or grows. It is replaced, and the old list becomes a forwarding record (`MEL_FORWARD`): the list that took its place, then the numbers of the entries it dropped. An iterator's next step follows the records to the map's list and moves its index back two for each dropped entry before it (`MapListFollow` in `Goccia.VM`). An iterator left part-way keeps only these small records alive, so it never stops the compaction. A `clear` empties the list in place and bumps the map's clear count (`Pad`); an iterator that sees a new count starts again at the beginning of the map's list. Only a `forEach` that is under way holds compaction off: the map's `Native` counts those.

### Weak Collections

`WeakMap`, `WeakSet`, `WeakRef` and `FinalizationRegistry` are classes in the builtins5 prelude (`source/engine/prelude/builtins5.js`) over natives from `Goccia.Weak`. WeakMap and WeakSet keep their entries in an ephemeron table outside the heap: an entry's value is reachable only while its key is. A WeakRef or FinalizationRegistry cell keeps its target in an untraced box; after each collection `Goccia.Weak` clears the boxes whose targets died and queues the registries' cleanup, which the event loop runs one job at a time. WeakRef targets returned by the constructor or `deref()` stay alive until the current job ends. Keys and targets must satisfy ES2026 §9.13 CanBeHeldWeakly: objects and unregistered symbols.

### Promises

A promise is an `okPromise` object (`Goccia.Promise`): `Aux1` the result, `Aux2` its reactions (none, one, or a chain of them, [`Goccia.ValueChain`](garbage-collector.md#gated-growth-points)), `Pad` the state, and an `OFlags` bit for `[[PromiseIsHandled]]`. Its reactions run as jobs on the [microtask queue](architecture.md#synchronous-microtask-queue). An `await` reaction holds the suspended async function and resumes it directly.

## Binary Data

`Goccia.Typed` holds the storage; `Goccia.TypedArrays` implements the constructors and prototypes (ES2026 §25.1, §23.2, §25.3).

- **ArrayBuffer** (`okArrayBuffer`) — `Aux1` is the bytes cell (`ckBytes`), whose length is the capacity (`maxByteLength` for a resizable buffer); `Aux2` is the current byte length. `OFlags` carries `bfResizable`, `bfDetached` and `bfImmutable`. Detaching (`DetachBuffer`) drops the bytes, and every view then sees length 0. An external buffer (`bfExternal`, `NewArrayBufferOverBytes`) uses an embedder's `TBytes` in place instead: `Aux1` is undefined, `Native` is the bytes' address, and a per-engine registry holds the reference until the buffer is collected, detached or its engine ends. Read a buffer's bytes through `BufferData` and `BufferLen`, never `Aux1`; a fast path that reads or writes the bytes cell directly tests `bfNoCellRead` or `bfNoCellWrite` first.
- **SharedArrayBuffer** — an `okArrayBuffer` with `bfShared`, whose `Native` is a reference-counted block outside every heap (`Goccia.Shared`). The block never moves; a growable buffer reserves its maximum length up front. The block can be handed to another engine's thread, which wraps it in an object of its own.
- **Typed arrays** (`okTypedArray`) — `Aux1` the buffer, `Aux2` the fixed length or -1 for a length-tracking view, `Pad` the byte offset, `OFlags` the element kind (`TAKind`). The twelve kinds include `Float16Array`, `BigInt64Array` and `BigUint64Array`. `TALength` follows TypedArrayLength, so a view out of bounds or over a detached buffer has length 0. Integer-index reads and writes never reach the prototype chain (ES2026 §10.4.5).
- **DataView** (`okDataView`) — a view with endian-aware reads and writes over either buffer type.

## Realms

A realm's intrinsics and global object live in threadvars while it runs: `ObjectProto`, `FunctionProto`, `ArrayProto`, `ErrorProto` and the rest in `Goccia.Core` and `Goccia.VM`, plus each built-in unit's own. `SwitchRealm` saves the running realm's values and loads another's; a function carries its realm in `Pad`, and a call to another realm's function switches to it for the call. `CreateRealm` reruns the built-ins' Init procedures for a new realm (ShadowRealm, `$262.createRealm`), and `CreateHostRealm` the host's web preludes too. Each threadvar that holds realm state is registered with `RealmVals` (or `RealmPtrs`, `RealmInts`) so the switch covers it. See [Adding a New Built-in Type](adding-built-in-types.md) for the registration a new built-in needs.

## GC Integration

The collector is precise and moves young cells ([Garbage Collector](garbage-collector.md)). Code that handles `TValue`s follows these rules:

- **Any allocation can move young cells.** A `TValue` in a Pascal local is stale after anything that may allocate or run JavaScript. Keep it on the temporary root stack (`PushRoot`, `RootAt`, `PopRoots`) and read it back from there, or re-read it from a rooted place (`Args`, a rooted threadvar).
- **Threadvars that hold values are roots.** Register them once with `AddRoot` (`AddRootRange` for an array).
- **Traced fields.** The collector traces an object's slots, `Elements`, `Overflow`, `Aux1`, `Aux2` and its shape's prototype. `Native` and `Pad` are not traced: never keep a heap value there.
- **Write barrier.** Storing a pointer into an object that may be old needs `WriteBarrier` on its header. `SetSlot`, `AddProperty` and `DefineOwn` do it; a direct store into `Aux1` or `Aux2` must do it itself.
- **Outside the heap.** Atoms, shapes, function templates and symbols are not collected cells. Memory a cell owns outside the heap is released from a hook such as `GCFinalizeHook` (`Goccia.Shared` releases SharedArrayBuffer blocks that way).

`scripts/engine/gcstress-tests.py` runs the test suite with a small nursery and heap verification to find missed roots and barriers.

## Error Values

See [Errors](errors.md) for the error types and their display, and [JSON Output](json-output.md) for the JSON envelope.

An Error instance is an `okError` object with a `message` property and, under GocciaScript's hosts, a `stack` property (`AttachStack`). Native code makes one with `MakeError(Proto, Msg)` and throws through `ThrowError(Kind, Msg)` or `ThrowTypeError(Msg)`, which set `Pending` and return `False`:

```pascal
if not IsObject(Args[0]) then
  Exit(ThrowTypeError('this is not a Foo object'));
```

There is no Pascal exception for a JavaScript throw. A native that gets `False` from a routine it called returns `False` itself, leaving `Pending` as it is; the VM unwinds through its own handler records, and the dispatch loop has no Pascal `try`. Pascal exceptions are for engine set-up failures, such as a prelude that does not compile, and for the shared front end: the parser and lexer raise `TGocciaSyntaxError` and `TGocciaLexerError` (subclasses of `TGocciaError` in `Goccia.Error`), which `Goccia.Eval` turns into a `SyntaxError`, or a `ReferenceError` for `TGocciaReferenceError`, with the source position.
