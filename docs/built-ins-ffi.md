# FFI Built-ins

*For script authors calling native libraries through GocciaScript's unsafe FFI.*

## Executive Summary

- **Explicit opt-in** — FFI needs the engine's `ffi` capability; without it the `FFI` global is absent, and `FFI.open` checks every library path against the granted scopes
- **Compositional native types** — `FFI.struct`, `FFI.union`, and `FFI.array` describe naturally aligned native layouts that can nest and pass by value
- **Calls both ways** — `library.bind` and function pointers that C returns or stores are functions to call; `FFI.callback` lets C call JavaScript, on the callback's own runtime thread only
- **Native memory** — an `FFIPointer` reads, writes and copies the memory behind it, and `Type.at(pointer)` is a live view of a structure there
- **Exact numbers** — `i64` and `u64` are BigInts, and a value that is not a number, or does not fit its type, throws instead of being converted
- **Unsafe boundary** — closing a library invalidates the pointers, views and functions it gave, but the engine cannot make arbitrary native code or the memory it owns safe

## Runtime Opt-in

The Foreign Function Interface calls native shared libraries. It is available only when the engine's capability set grants `ffi`: `TGocciaEngine` installs the `FFI` global (`InstallFFI` in `Goccia.FFI`) when its `Capabilities` grant it, and not otherwise. CLI tools grant `ffi` for `--allow-ffi` (every library) or `--allow-ffi=<library>,...` (only those paths, relative to the working directory), or for `"allow-ffi"` in a config file's `permissions` block, whose relative scopes resolve against that file, once the config is trusted (`--trust`) or accepted for the run (`-P`); see [Config trust](permissions.md#config-trust). A `--deny-ffi` scope refuses a library whatever allows it.

`FFI.open(path)` checks the path against the `ffi` scopes and throws `PermissionDenied` (`ffi: <path>`) for a library outside them; see [Permissions](permissions.md#read-and-ffi-paths). A path the loader would receive as another name fails to load with a `TypeError` instead of opening a different file; [Permissions](permissions.md#read-and-ffi-paths) has the rule. Libraries that the library needs from its own directory load with it, except on Windows for a library inside a [provider package](provider-imports.md#verify-on-load). The path may also be a `file:` URL, as a `URL` object or a string, which is judged as the host path it names: `FFI.open(new URL("./native/libx.so", import.meta.url))` opens a library beside the calling module. A library inside a [provider package](provider-imports.md) is hashed against its lockfile pin before it is loaded.

On macOS a library that opens windows or menus works only on the process's main thread. GocciaRunner runs a script there when it is the run's only one, and GocciaREPL its session; the files of a run with several each get a thread of their own, where such a library ends the process. A [host](embedding.md) that embeds the engine chooses the thread itself.

## FFI Global Object

| Method/Property | Description |
|--------|-------------|
| `FFI.open(path)` | Open a dynamic library, returning an `FFILibrary` |
| `FFI.struct(fields)` | Declare a native-layout structure type. Field declaration order determines layout. |
| `FFI.union(fields)` | Declare a native-layout union type whose fields share storage. |
| `FFI.array(elementType, length)` | Declare a fixed-length inline array type. |
| `FFI.callback(signature)` | Declare a native callback type. `signature` uses the same `{ args, returns }` shape as `library.bind`, and takes [`stdcall`](#stdcall-callbacks) for callbacks of the Windows API. |
| `FFI.nullable("utf8string")` | Declare an explicit nullable UTF-8 string type for a bound native-function argument. |
| `FFI.varargs(types, values)` | Create the one explicit typed tail required by a variadic bound function call. |
| `FFI.metadata(value)` | Return aggregate backing metadata without conflicting with exact native field names. |
| `FFI.nullptr` | Singleton null pointer value |
| `FFI.suffix` | Platform library suffix (`.dylib`, `.so`, `.dll`) |

## FFILibrary Methods

| Method/Property | Description |
|--------|-------------|
| `library.bind(funcName, signature)` | Bind a native function. Each entry in `{ args, returns }` is a scalar type name or FFI type descriptor. Returns a callable function. |
| `library.symbol(name)` | Get a raw pointer to a named symbol |
| `library.close()` | Close the library: its bound functions and pointers throw from then on. A library a function was bound or a symbol taken from stays loaded until the process ends, because its threads and cleanup functions can still run its code. Any other library is unloaded. |
| `library.path` | The path argument passed to `FFI.open`, as given (a `URL` is reported as its href) |
| `library.closed` | Whether the library has been closed |

## FFIPointer

| Method/Property | Description |
|----------|-------------|
| `ptr.address` | Numeric address, as a Number |
| `ptr.isNull` | Whether the pointer is null |
| `ptr.read(type, index = 0)` | The value of `type` stored at the pointer |
| `ptr.write(type, value, index = 0)` | Store a value of `type` there |
| `ptr.offset(bytes)` | A pointer that many bytes on |
| `ptr.copyTo(destination)` | Fill an `ArrayBuffer`, `SharedArrayBuffer`, `TypedArray`, `DataView` or aggregate value with the bytes at the pointer |
| `ptr.copyFrom(source)` | Write such a buffer's bytes at the pointer |

[Native Memory](#native-memory) describes the methods.

## Type Descriptors and Aggregate Values

Supported scalar types are `i8`, `i16`, `i32`, `i64`, `u8`, `u16`, `u32`, `u64`, `f32`, `f64`, `pointer`, `utf8string`, `bool`, and `void` (return only). `i64`/`u64` are not available on i386. [Numbers](#numbers) says which values the numeric types take. Top-level `f32` arguments may be mixed with integer, pointer, and aggregate arguments; the ABI planner assigns every argument independently. A `utf8string` is an argument or a result; for a `char*` field, use `pointer` and read its [text](#native-memory).

`FFI.struct`, `FFI.union`, and `FFI.array` return compositional type descriptors. Descriptors expose `kind`, `size`, and `alignment`; array descriptors also expose `length`. Calling `descriptor.create(initializer)` returns an aggregate value backed by an `ArrayBuffer`; `descriptor.at(pointer)` returns a view of [native memory](#native-memory). Structure and union fields use property access, arrays use numeric indices, and nested aggregate reads return views sharing the root buffer. Aggregate values expose `buffer`, `byteOffset`, and `size` (plus `length` for arrays) when those names do not collide with declared fields. Exact native field names take precedence. `FFI.metadata(value)` always returns the backing `buffer` (`null` for a view of native memory), `byteOffset`, and `size`, plus `length` for arrays. Detaching that buffer invalidates the root value and all nested views.

Layouts follow the current platform's native C ABI, including natural alignment, padding, register classification, indirect arguments, and hidden returns. Packed layouts, bitfields, custom alignment, non-native calling conventions, and bare C array-parameter decay are not modeled. On 32-bit Windows, `bind` also calls `stdcall` functions, as those of the Windows API are, and a callback can be one with [`stdcall: true`](#stdcall-callbacks). Use `FFI.array` for inline array storage, such as an array field or the ABI shape of a wrapper aggregate.

```javascript
const Bytes4 = FFI.array("u8", 4);
const Word = FFI.union({ asU32: "u32", asBytes: Bytes4 });
const Point = FFI.struct({ x: "f64", y: "f64" });
const Packet = FFI.struct({ header: Bytes4, payload: Word, point: Point });

const transform = library.bind("transform_packet", {
  args: [Packet],
  returns: Packet,
});

const packet = Packet.create({
  header: Bytes4.create([1, 2, 3, 4]),
  payload: Word.create({ asU32: 5 }),
  point: Point.create({ x: 6, y: 7 }),
});

const result = transform(packet);
result.point.x;
```

Pointer arguments accept `FFIPointer`, `ArrayBuffer`, `SharedArrayBuffer`, `TypedArray`, FFI aggregate values, persistent callback handles, function pointers, or `null`.

A `TypedArray` passes the address of its first element in the buffer's current data block, so a view of a resized or grown buffer passes the bytes it views now. A view with no elements passes a native null pointer: an empty view, a view of a detached buffer, or a view past the end of its shrunk buffer. An empty `ArrayBuffer` or `SharedArrayBuffer` also passes null. The address is valid only during the call; script code that resizes the buffer while the native function runs (from a callback) leaves it pointing at the old block.

## Numbers

The same rules hold for arguments, fields and elements, callback results, variadic values and `ptr.write`. Nothing is converted, and no script runs to convert a value.

| Type | Takes | Gives |
|------|-------|-------|
| `i8`, `i16`, `i32`, `u8`, `u16`, `u32` | A Number that is an integer in the type's range | Number |
| `i64`, `u64` | A BigInt in the type's range, or a [safe integer](https://developer.mozilla.org/docs/Web/JavaScript/Reference/Global_Objects/Number/isSafeInteger) Number | BigInt |
| `f32`, `f64` | Any Number, `NaN` and the infinities included; `f32` rounds | Number |
| `bool` | Any value, by its truthiness | Boolean |

- **Another type of value**, such as `"5"`, `null`, `undefined`, `true` or an object, throws a `TypeError`.
- **A number that does not fit**, a fraction, `NaN` or one out of range, throws a `RangeError`.

The error names the function and the argument, or the field:

```text
FFI function add_i32: argument 2 (i32) must be an integer from -2147483648 to 2147483647, got a string
FFI field width (u16) must be an integer from 0 to 65535, got 70000
```

Convert a value where the script means to: `Number(text)`, `Math.trunc(x)`, `x | 0` for an `i32` that wraps, or `x >>> 0` for the unsigned result of a bit operation. A result that is a BigInt mixes with Numbers only after `Number(value)`, which is exact up to `Number.MAX_SAFE_INTEGER`.

## Native Memory

`ptr.read` and `ptr.write` take any type a structure field can have: a scalar's name or a descriptor. `index` counts elements of that type, as `p[index]` does in C, and may be negative. Left out or `undefined`, it is 0, as is `offset`'s `bytes`.

```javascript
const Point = FFI.struct({ x: "f64", y: "f64" });
const points = library.bind("get_points", { args: [], returns: "pointer" })();

points.read("f64");          // the first x
points.read(Point, 2);       // a copy of the third point
points.write("f64", 1.5, 1); // the first y

const third = Point.at(points, 2);
third.x += 10; // changes the native memory
```

- **Copy or view.** `ptr.read(Type)` copies a structure, union or array into a value of its own, which stays valid whatever C does with the memory. `Type.at(pointer, index = 0)` is a view: every access to a field reads or writes the native memory at that moment. A view has no `ArrayBuffer`, so its `buffer`, there and in `FFI.metadata`, is `null`. It can be passed where its type or a `pointer` is expected.
- **Text.** `ptr.read("utf8string")` decodes the NUL-terminated text at the pointer, and takes no index but 0. For an element of a `char**`, read the pointer first: `names.read("pointer", i).read("utf8string")`. To write text, encode it and copy its bytes: `ptr.copyFrom(new TextEncoder().encode(text + "\0"))`.
- **Bytes.** `copyTo` and `copyFrom` copy as many bytes as the buffer, view or aggregate holds, so its length is the length of the copy: `const pixels = new Uint8Array(size); ptr.copyTo(pixels)`. Pointers copied into a buffer or a view, a structure's own `buffer` included, belong to no library; copy into the structure itself to keep that.
- **After `close()`.** A pointer, every pointer read or copied through it, and every view of its memory throw a `TypeError` once the library they came from is closed. So do the pointers that library passed to a callback. Copied numbers stay valid. A pointer that C itself writes into a script's buffer or structure, as an out-parameter, belongs to no library, and to a callback only once the script reads it, so the script must not use it after `close()`.
- **Null.** Reading, writing, copying, viewing or `offset` through a null pointer throws a `TypeError`, whatever the index.

The engine cannot know how long native memory is, or whether C has freed it: an index past the end, a pointer that was freed, or the address of a buffer that has since been collected reads or overwrites whatever is there, or ends the process.

## Function Pointers

A callback type also describes a function that C owns. As the type of a result, a field, a callback's argument or `ptr.read`, it gives a function that calls the native code, or `null` for a null pointer:

```javascript
const Operation = FFI.callback({ args: ["i32", "i32"], returns: "i32" });
const Plugin = FFI.struct({ version: "u32", add: Operation, reset: Operation });

const plugin = Plugin.at(library.bind("get_plugin", { args: [], returns: "pointer" })());
plugin.add(40, 2);              // 42
if (plugin.reset) plugin.reset(0, 0);

const add = Operation.at(library.symbol("add_i32")); // a pointer of no declared type
```

Such a function checks its arguments like a bound one and throws a `TypeError` once its library is closed. It has an `address`, and the same address, type and library give the same function. A pointer to a script's own callback, and a function made of it, throw once that callback is closed, which for a call-scoped one is when its call returns; such a function must have the callback's own type. Passed back to C, where its own callback type or a `pointer` is expected, it is the native function itself. A structure's callback field takes one, a persistent handle, or `null`; an argument and a callback's result take no `null`, so declare a parameter that may be null as a `pointer`. Function pointers with variadic arguments are not supported; bind such a function by its name.

## Nullable UTF-8 Arguments

Plain `utf8string` retains its existing JavaScript string-coercion behavior. Use `FFI.nullable("utf8string")` when JavaScript `null` must map to a native null pointer:

```javascript
const stringLength = library.bind("string_length", {
  args: [FFI.nullable("utf8string")],
  returns: "i32",
});

stringLength("hello"); // 5
stringLength(null);    // native NULL
```

Non-null values must be strings containing well-formed UTF-16 without embedded NUL characters. GocciaScript encodes them into temporary NUL-terminated UTF-8 buffers that are valid only for the duration of the native call; native code must not retain those pointers after the call returns. Nullable descriptors currently support only `utf8string`, only in bound native-function argument positions. Aggregate storage, return types, and callback signatures reject them so the API does not imply unsupported ownership or lifetime semantics.

## Variadic Native Calls

Set `variadic: true` on a bound native-function signature and pass exactly one `FFI.varargs(types, values)` marker after the ordinary fixed arguments. The type and value arrays must have equal lengths, of at most 64. GocciaScript validates and plans the complete call before entering native code.

```javascript
const sum = library.bind("sum_values", {
  args: ["i32"],
  variadic: true,
  returns: "i32",
});

sum(3, FFI.varargs(["i8", "i16", "i32"], [10, 20, 12]));
```

The variadic planner applies the C default argument promotions: `f32` becomes `f64`, while `bool`, `i8`, `i16`, `u8`, and `u16` become `i32`. Other argument descriptors follow the platform's variadic calling convention. On most targets that is the ordinary classification; Windows x64 also copies a floating-point argument in the first four positions into the matching integer register, and Apple ARM64 passes the variadic tail on the stack, each value in 8-byte slots of its own.

Windows ARM64 passes every argument of a variadic function, fixed ones included, as 8-byte slots in `x0`-`x7` and then on the stack. It uses no floating-point registers, gives homogeneous floating-point aggregates no special treatment, passes an aggregate larger than 16 bytes by pointer, and splits an aggregate that starts in `x7` between that register and the stack.

Variadic callbacks are not supported.

## Callbacks

`FFI.callback({ args, returns })` declares the ABI signature native code uses to call JavaScript. Passing a JavaScript callable directly to a callback-typed argument creates a call-scoped callback that is pinned for the native call and closed when that call returns. Call-scoped callbacks are non-escapable: native code must not retain or invoke their pointers after the native call returns. Use `CallbackType.create(callable)` when native code must retain the function pointer across calls; the returned persistent handle exposes `address`, `closed`, and an idempotent `close()` method. Native code must stop retaining the pointer before the handle is closed.

```javascript
const Compare = FFI.callback({
  args: ["pointer", "pointer"],
  returns: "i32",
});

const sort = library.bind("sort_values", {
  args: ["pointer", "i32", Compare],
  returns: "void",
});

sort(values, values.length, (left, right) => compareValues(left, right));

const persistent = Compare.create(compareValues);
registerComparator(persistent);
// Native code unregisters the pointer before this call.
persistent.close();
```

Callbacks may enter JavaScript only on the runtime thread that created them. A foreign-thread invocation returns the callback ABI's zero value and raises `TypeError` after the enclosing native call returns. If JavaScript throws, native code receives the zero value; later callbacks in that native call are suppressed, and the original exception is rethrown after native code returns. When the system has no memory for the callback, that ends the run in the same way, and no script can catch it. No Pascal or JavaScript exception unwinds through a native callback frame. Callback `utf8string` returns are rejected because their storage lifetime cannot be guaranteed. A callback that returns a `pointer` takes an `FFIPointer`, a [function pointer](#function-pointers), a view of native memory or `null`, and no buffer of the script's, for the same reason.

Native code can call back on another stack than the one it was called on, such as a coroutine's. The engine finds where that stack ends, so a recursion in the callback ends with a `RangeError` there too. Outside Windows, the page directly below the stack has to be one that nobody may access (`PROT_NONE`). Where the engine finds none, the callback does not run, and the native call throws an `Error`. It cannot always tell; see [Embedding: Threading](embedding.md#threading).

### `stdcall` Callbacks

On 32-bit Windows, the callbacks that the Windows API takes are `stdcall`: the callback removes its own arguments from the stack. An FFI callback is `cdecl` and leaves them there, unless its signature has `stdcall: true`:

```javascript
const EnumProc = FFI.callback({
  args: ["pointer", "pointer"],
  returns: "i32",
  stdcall: true,
});

const user32 = FFI.open("user32.dll");
const enumWindows = user32.bind("EnumWindows", {
  args: [EnumProc, "pointer"],
  returns: "i32",
});

let windows = 0;
enumWindows(() => {
  windows++;
  return 1;
}, null);
```

A callback cannot tell which of the two its caller expects, and the wrong one ends the program. Set `stdcall` for a callback that the C declaration marks `CALLBACK`, `WINAPI` or `__stdcall`, and for no other. Every other platform has one convention for both, so the option changes nothing there, and one script runs on all of them. `bind` and function pointers need no such option, since the engine can call both kinds.

## Limits

- Function and callback signatures support at most 64 arguments. For variadic calls, this limit applies to the combined fixed prefix and explicit tail.
- At most 64 persistent or call-scoped callbacks may be active in the process at once. Closing a persistent handle or returning from a call-scoped callback releases its slot.
- Structures and unions support at most 256 fields, descriptor nesting is limited to 32 levels, and one aggregate may occupy at most 65,536 bytes.
- An engine makes at most 16,777,216 bound functions and function pointers, and at most 16,777,216 fields across its structures, unions and arrays, where every element of an array counts as one. Nothing gives them back, so define a type once and keep it. Past either limit, `bind`, whatever makes a function pointer, `FFI.struct`, `FFI.union` and `FFI.array` throw a `RangeError`.
- What the engine keeps for a script's FFI counts against [`--max-memory`](permissions.md#limits-and-units): each open library, bound function, function pointer, type and list of variadic types until the engine ends, also after `close()`. Closing a callback gives back its signature; about 50 bytes of a persistent one stay. A structure, union or array also keeps a record for each pointer written into it, until it is collected. What does not fit throws the memory `RangeError`. Memory that C allocates is not counted: the engine does not see it.
- FFI remains an unsafe runtime opt-in. Lifetime and thread guards prevent the documented engine-side hazards but cannot make arbitrary native code memory-safe.

## Related Documentation

- [Built-in Objects](built-ins.md) — index of core and runtime built-ins
- [ADR 0095](adr/0095-custom-bidirectional-ffi-abi-engine.md) — custom bidirectional ABI architecture and trade-offs
- [ADR 0102](adr/0102-explicit-bounded-ffi-call-descriptors.md) — explicit bounded high-arity, variadic, aggregate-metadata, and nullable-call contracts
- [ADR 0428](adr/0428-ffi-memory-function-pointers-and-exact-numbers.md) — native memory, function pointers, BigInt 64-bit integers, and checked numbers
- [ADR 0431](adr/0431-ffi-libraries-stay-loaded.md) — why a library a script used stays loaded
