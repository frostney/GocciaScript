# FFI Built-ins

*For script authors calling native libraries through GocciaScript's unsafe FFI.*

## Executive Summary

- **Explicit opt-in** — FFI needs the engine's `ffi` capability; without it the `FFI` global is absent, and `FFI.open` checks every library path against the granted scopes
- **Compositional native types** — `FFI.struct`, `FFI.union`, and `FFI.array` describe naturally aligned native layouts that can nest and pass by value
- **Bidirectional calls** — `library.bind` calls native functions, while `FFI.callback` exposes JavaScript callables to native code through GocciaScript's custom ABI machinery
- **Runtime-thread callbacks** — callbacks may enter JavaScript only on their owning runtime thread, and failures are deferred until the enclosing native call returns
- **Guarded lifetimes** — closing a library invalidates its dependents immediately and delays physical unloading until those dependents are released
- **Unsafe boundary** — guards cover documented engine-side hazards, but arbitrary native code remains outside JavaScript memory safety

## Runtime Opt-in

The Foreign Function Interface calls native shared libraries. It is available only when the engine's capability set grants `ffi`: `TGocciaEngine` installs the `FFI` global (`InstallFFI` in `Goccia.FFI`) when its `Capabilities` grant it, and not otherwise. CLI tools grant `ffi` for `--allow-ffi` (every library) or `--allow-ffi=<library>,...` (only those paths, relative to the working directory), or for `"allow-ffi"` in a config file's `permissions` block, whose relative scopes resolve against that file, once the config is trusted (`--trust`) or accepted for the run (`-P`); see [Config trust](permissions.md#config-trust). A `--deny-ffi` scope refuses a library whatever allows it.

`FFI.open(path)` checks the path against the `ffi` scopes and throws `PermissionDenied` (`ffi: <path>`) for a library outside them; see [Permissions](permissions.md#read-and-ffi-paths). A path the loader would receive as another name fails to load with a `TypeError` instead of opening a different file; [Permissions](permissions.md#read-and-ffi-paths) has the rule. Libraries that the library needs from its own directory load with it. The path may also be a `file:` URL, as a `URL` object or a string, which is judged as the host path it names: `FFI.open(new URL("./native/libx.so", import.meta.url))` opens a library beside the calling module. A library inside a [provider package](provider-imports.md) is hashed against its lockfile pin before it is loaded.

On macOS a library that opens windows or menus works only on the process's main thread. GocciaRunner runs a script there when it is the run's only one, and GocciaREPL its session; the files of a run with several each get a thread of their own, where such a library ends the process. A [host](embedding.md) that embeds the engine chooses the thread itself.

## FFI Global Object

| Method/Property | Description |
|--------|-------------|
| `FFI.open(path)` | Open a dynamic library, returning an `FFILibrary` |
| `FFI.struct(fields)` | Declare a native-layout structure type. Field declaration order determines layout. |
| `FFI.union(fields)` | Declare a native-layout union type whose fields share storage. |
| `FFI.array(elementType, length)` | Declare a fixed-length inline array type. |
| `FFI.callback(signature)` | Declare a native callback type. `signature` uses the same `{ args, returns }` shape as `library.bind`. |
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
| `library.close()` | Logically close the library and invalidate its bound functions and symbol pointers. Native unloading waits until all dependents are released, which happens when the engine is torn down. |
| `library.path` | The path argument passed to `FFI.open`, as given (a `URL` is reported as its href) |
| `library.closed` | Whether the library has been closed |

## FFIPointer Properties

| Property | Description |
|----------|-------------|
| `ptr.address` | Numeric address |
| `ptr.isNull` | Whether the pointer is null |

## Type Descriptors and Aggregate Values

Supported scalar types are `i8`, `i16`, `i32`, `i64`, `u8`, `u16`, `u32`, `u64`, `f32`, `f64`, `pointer`, `utf8string`, `bool`, and `void` (return only). `i64`/`u64` are not available on i386. Top-level `f32` arguments may be mixed with integer, pointer, and aggregate arguments; the ABI planner assigns every argument independently.

`FFI.struct`, `FFI.union`, and `FFI.array` return compositional type descriptors. Descriptors expose `kind`, `size`, and `alignment`; array descriptors also expose `length`. Calling `descriptor.create(initializer)` returns an aggregate value backed by an `ArrayBuffer`. Structure and union fields use property access, arrays use numeric indices, and nested aggregate reads return views sharing the root buffer. Aggregate values expose `buffer`, `byteOffset`, and `size` (plus `length` for arrays) when those names do not collide with declared fields. Exact native field names take precedence. `FFI.metadata(value)` always returns the backing `buffer`, `byteOffset`, and `size`, plus `length` for arrays. Detaching that buffer invalidates the root value and all nested views.

Layouts follow the current platform's native C ABI, including natural alignment, padding, register classification, indirect arguments, and hidden returns. Packed layouts, bitfields, custom alignment, non-native calling conventions, and bare C array-parameter decay are not modeled. On 32-bit Windows, `bind` also calls `stdcall` functions, as those of the Windows API are. Use `FFI.array` for inline array storage, such as an array field or the ABI shape of a wrapper aggregate.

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

Pointer arguments accept `FFIPointer`, `ArrayBuffer`, `SharedArrayBuffer`, `TypedArray`, FFI aggregate values, persistent callback handles, or `null`.

A `TypedArray` passes the address of its first element in the buffer's current data block, so a view of a resized or grown buffer passes the bytes it views now. A view with no elements passes a native null pointer: an empty view, a view of a detached buffer, or a view past the end of its shrunk buffer. An empty `ArrayBuffer` or `SharedArrayBuffer` also passes null. The address is valid only during the call; script code that resizes the buffer while the native function runs (from a callback) leaves it pointing at the old block.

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

Set `variadic: true` on a bound native-function signature and pass exactly one `FFI.varargs(types, values)` marker after the ordinary fixed arguments. The type and value arrays must have equal lengths. GocciaScript validates and plans the complete call before entering native code.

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

Callbacks may enter JavaScript only on the runtime thread that created them. A foreign-thread invocation returns the callback ABI's zero value and raises `TypeError` after the enclosing native call returns. If JavaScript throws, native code receives the zero value; later callbacks in that native call are suppressed, and the original exception is rethrown after native code returns. When the system has no memory for the callback, that ends the run in the same way, and no script can catch it. No Pascal or JavaScript exception unwinds through a native callback frame. Callback `utf8string` returns are rejected because their storage lifetime cannot be guaranteed.

A callback is always `cdecl`. On 32-bit Windows, do not give one to a function that expects a `stdcall` callback, such as `EnumWindows`.

## Limits

- Function and callback signatures support at most 64 arguments. For variadic calls, this limit applies to the combined fixed prefix and explicit tail.
- At most 64 persistent or call-scoped callbacks may be active in the process at once. Closing a persistent handle or returning from a call-scoped callback releases its slot.
- Structures and unions support at most 256 fields, descriptor nesting is limited to 32 levels, and one aggregate may occupy at most 65,536 bytes.
- An engine makes at most 16,777,216 bound functions, and at most 16,777,216 fields across its structures, unions and arrays, where every element of an array counts as one. Nothing gives them back, so define a type once and keep it. Past either limit, `bind`, `FFI.struct`, `FFI.union` and `FFI.array` throw a `RangeError`.
- FFI remains an unsafe runtime opt-in. Lifetime and thread guards prevent the documented engine-side hazards but cannot make arbitrary native code memory-safe.

## Related Documentation

- [Built-in Objects](built-ins.md) — index of core and runtime built-ins
- [ADR 0095](adr/0095-custom-bidirectional-ffi-abi-engine.md) — custom bidirectional ABI architecture and trade-offs
- [ADR 0102](adr/0102-explicit-bounded-ffi-call-descriptors.md) — explicit bounded high-arity, variadic, aggregate-metadata, and nullable-call contracts
