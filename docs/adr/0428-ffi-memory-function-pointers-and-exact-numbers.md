# FFI memory is reached through type descriptors, and numbers cross it exactly

**Date:** 2026-12-29
**Area:** `ffi`, `runtime`
**Extends:** [ADR 0095](0095-custom-bidirectional-ffi-abi-engine.md), [ADR 0102](0102-explicit-bounded-ffi-call-descriptors.md)
**Related:** [#3933](https://github.com/frostney/GocciaScript/issues/3933)

## Context

FFI could describe a structure and pass it by value, but not look at one behind a pointer. A function pointer that C
returned was a pointer object that could not be called. `i64` and `u64` went through Number and lost bits above 2^53
without an error, and an argument of any type was converted: `"x"` and `undefined` reached C as 0. Most C libraries
need at least one of these.

What other runtimes do, measured or read in the source of Node.js 26.15.1, Bun 1.5.0 and Deno 2.9.10:

| | Memory | Function pointers | 64-bit results | A value that does not fit an `i32` |
| --- | --- | --- | --- | --- |
| Node.js | `getInt32(ptr, offset)`, one per type | registered with a signature by address | BigInt | TypeError |
| Bun | `read.i32(ptr, offset)`, `toArrayBuffer` | `CFunction({ ptr, ... })` | BigInt | wraps |
| Deno | `UnsafePointerView.getInt32(offset)` | `UnsafeFnPointer(ptr, definition)` | BigInt | TypeError; `i8` and `i16` wrap |

None of them reads a structure's field by name, so a script there computes offsets by hand. Deno's structure types are
lists of types for passing by value. txiki.js goes the other way, with typed pointers and `deref()`. Our descriptors
already know their layout.

## Decision

**Memory is reached through a type.** `pointer.read(type, index)` and `pointer.write(type, value, index)` take every
type a structure field can have; the index counts elements, as in C. An aggregate is read as a copy. `Type.at(pointer,
index)` is a view whose fields read and write the native memory at each access. `offset(bytes)` moves a pointer, and
`copyTo` and `copyFrom` move bytes in bulk, with the length of the buffer they are given.

- A copy is the default of `read` because it cannot dangle. A view is needed to change one field of a structure C
  owns, and the word `at` marks the place where memory is shared.
- A view is not an `ArrayBuffer` over native memory. Such a buffer would outlive `close()` in every typed array made of
  it, and could not be refused after it. A view asks its pointer at every access, so it is.
- `read("utf8string")` decodes the text *at* the pointer, though a `utf8string` value is a `char*` elsewhere. Text at
  the pointer is what a script has after a call that returns a string it must free. Reading a `char*` first would follow
  the text's own bytes as an address when a script meant the text, which ends the process; reading text where a `char*`
  is gives an error or odd text.
- A pointer read or copied through memory belongs to the library the first pointer came from, and closes with it. So
  does a pointer C passes to a callback, which belongs to the library whose call runs. What a script stores in native
  memory, and what C writes into a script's buffer, is not tracked: either can change at any time.

**A callback type describes a function in both directions.** Where a value of that type comes from C, as a result, a
field, a callback argument or a read, the script gets a function, or `null` for a null pointer. `CallbackType.at(pointer)`
makes one from an untyped pointer. It replaces the `FFIPointer` those places gave before, and keeps `address`. The
engine keeps one function per address, type and library: reading a table's field in a loop makes nothing new. Handed
back to C as its own type it is the native address, not a callback around it, so C may keep it.

The code of a script's own callback is the exception to "belongs to the library". The next callback, of any shape, can
get the same code once this one closes, so a pointer to it belongs to the callback from the moment the script takes it,
is refused after that closes, and is only called as the callback's own type.

**64-bit integers are BigInts everywhere they come from C**, and never sometimes Numbers: a type that depends on the
value breaks a script only on large data. A script may give a BigInt or a safe-integer Number.

**A number type takes only numbers that fit it.** Another type of value is a TypeError. A fraction, `NaN` or a value out
of range is a RangeError, as `BigInt(1.5)` is. Node.js uses TypeError for both, and so does Deno for 32-bit types; its
`i64` and `u64` drop the fraction and wrap. An error names the function and argument, the field, or the callback result.
No conversion runs script.

`bool` keeps truthiness and `utf8string` keeps its string conversion (ADR 0102). `pointer.address` stays a Number for
display and comparison; the pointer itself keeps every bit.

## Consequences

- Breaking: a script that adds an `i64` result to a Number, passes `"5"` or `1.5` for an integer, relies on wrapping, or
  reads `isNull` of a function pointer changes. Bit operations that produce a negative Number for a `u32` need `>>> 0`.
- A read or write cannot be checked against the memory's length, or against `free`. FFI stays an unsafe opt-in.
- A function pointer uses one of an engine's 16,777,216 bindings until the engine ends.
- Function pointers with variadic arguments, packed layouts and callbacks from other threads stay unsupported.
