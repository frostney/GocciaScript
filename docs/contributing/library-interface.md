# The C Interface's Definition

*How libgoccia's C interface is defined, generated, changed and numbered.*

## Executive Summary

- **One definition** — `source/library/goccia.interface` says what the interface is. `goccia.h`, the Pascal declarations, the export list and the reference are generated from it
- **Two numbers** — a program compares the version, which goes up when something breaks, and may ask for the level, which goes up when something is added
- **Every call is guarded** — the generator wraps each function's body, so an exception becomes a status without the body doing anything for it

## The Files

| File | What it is |
|---|---|
| [`source/library/goccia.interface`](../../source/library/goccia.interface) | The definition: every type, constant and function, with its documentation. Only `GOCCIA_NUL_TERMINATED`, which is written in C, is in the generator |
| [`scripts/library/generate-interface.pas`](../../scripts/library/generate-interface.pas) | The generator |
| `source/library/goccia.h` | Generated: what a C or C++ program includes |
| `source/generated/Goccia.LibraryInterface.inc` | Generated: the constants, types and callback types in Pascal |
| `source/generated/Goccia.LibraryExports.inc` | Generated: each function's declaration and guard, and the export list |
| [`docs/libgoccia-reference.md`](../libgoccia-reference.md) | Generated: the header's content as a page, with links |
| [`source/library/GocciaLibrary.dpr`](../../source/library/GocciaLibrary.dpr) | What the functions do |
| [`scripts/library/library-test.c`](../../scripts/library/library-test.c) | The test, a C program ([Shared Library](../build-system.md#shared-library)) |

The generated files are committed. Every `lwpt build` runs the generator first. By hand, run
`./scripts/library/generate-interface.pas`; with `--check` it writes nothing and fails when a file is out of date, which
is what CI does.

## Adding a Function

1. Write it in `goccia.interface`, in the section it belongs to.
2. Run the generator.
3. Write its body in `GocciaLibrary.dpr`. For `goccia_new_number` that is `DoNewNumber`: it gets the engine as an object and text as a string, returns results in `out` parameters, and raises an exception to fail.
4. Add it to a case in `library-test.c`. Its `GOCCIA_FUNCTIONS` list looks up every function when the library is loaded, so one that is not exported fails there.
5. Raise `level`, once a release contains the library ([below](#numbers)).

A function without a last `goccia_error **error` has no generated guard: one marked `any-thread`, and one that returns
something else than a status. Its body is written whole, under the function's own name, and must let no exception out.
The three that take an engine or a value on any thread, `goccia_unref`, `goccia_wake` and `goccia_stop`, touch no
thread variable, a `try` included, and no memory of the engine's, so that a thread that only calls these leaves nothing
behind.

## The Format

A line that begins with `#` is a comment. An item begins with its kind and name. Lines that begin with `|` document it,
and the lines after them are its parameters or members:

```text
function goccia_run
| Runs source and the promise callbacks that are ready then.
engine : engine
name   : text
result : out value?
```

- `out T` is a pointer that the function writes to. When the call fails, it is set to 0, NULL or no value.
- `?` after a type means that the pointer may be NULL. Without it, NULL is `GOCCIA_INVALID_ARGUMENT`, except for a `pointer` or `const-pointer`: these are the program's own, and are handed on as they are.
- `returns T` after a function's name replaces `goccia_status`. `any-thread` says that any thread may call it, and `stoppable` that a ticket of `goccia_make_stoppable` is for such a call, which uses it up however it ends.
- The numbers of an enum's members go up.
- `enum`, `handle`, `struct` and `opaque` make a type, and `callback` a function pointer type. `prefix P` after an `enum` replaces the prefix of its members.

Most types have the same name in C. These become something else:

| Definition | In C | In the body |
|---|---|---|
| `bool` | `int32_t`, 0 or not | `Boolean` |
| `text` | `const char *` and a `size_t` length in bytes | `UnicodeString` |
| `utf16` | `const uint16_t *` and a length in code units | `UnicodeString` |
| `bytes` | `const uint8_t *` and a length | `TBytes` |
| `values` | `const goccia_value *` and a count | an open array of handles |
| `out text`, `out bytes` | a pointer to a buffer and to its length; the caller frees it with `goccia_free`. The pointer to the length of an `out text` may be NULL, because the text ends with a NUL | the same, as `out` |
| `value` | `goccia_value`, by value | a handle |
| `value-pointer` | `const goccia_value *` | only in callbacks |
| `out value?` | `goccia_value *` that may be NULL | a handle, as `out`, and `A<Name>Wanted`, which is False for NULL |

Two rules hold for every signature. A struct is passed by value to the library, and by pointer to a callback and out of a
function: no function returns a struct, and no callback takes one, because the languages that call C differ most there.
An enum is an `int32_t` with constants, because C leaves the size of its own enums to the compiler.

## The Pages for Host Programs

Three pages are for the people who use the library: [the tutorial](../libgoccia-tutorial.md),
[the guide](../libgoccia.md) and [the reference](../libgoccia-reference.md). The reference is generated. A script checks
the other two:

```bash
scripts/library/guide-test.py build/library/package-test/libgoccia-test-linux-x64   # after package-test.sh
scripts/library/guide-test.py --code
```

- **With a package** it follows both pages as a reader does. It runs their commands from top to bottom with the unpacked package, the first that fails ends the page, and it compares the output with the page. The command that downloads the library is left out. CI does this on every system but 32-bit Windows.
- **With `--code`**, in CI's documentation checks, it fails for a block of C, Rust, C# or Nim that doesn't stand word for word in one of the programs in [`examples/libgoccia`](../../examples/libgoccia).

## Numbers

The interface has a number of its own, apart from GocciaScript's version. It is at the top of the definition. Until
a release contains the library, both parts stay as they are.

| Change | Number |
|---|---|
| A new function, status, enum member or setting | `level` goes up |
| Something removed, a parameter changed, a promise of the documentation broken | `interface` goes up and `level` starts at 0 |

- **A break is allowed before GocciaScript 1.0**, and always gets a new number. The number is part of the library's file name, so that a program never loads a library it does not fit, and two of them can be installed side by side. It is also `interface-version` in `lwpt.toml`, where the build fails until they agree, in the first line of `GocciaLibrary.dpr`, which only a build for Windows checks, in `scripts/library/link-test.cmd`, which links `goccia-1.lib`, in the Rust and C# programs in `examples/libgoccia`, where `check-declarations.py` compares it, and in `examples/libgoccia/csharp/checkout.csproj`, which copies `goccia-1.dll` and builds on Windows only with the right name. The texts that name the files carry it too, and nothing checks them: the comment on `INTERFACE_VERSION` in `goccia.interface`, [Installation](../installation.md), [Embedding with libgoccia](../libgoccia.md) and [Build System](../build-system.md#shared-library).
- **Values of enums and statuses are never reused.** The library may return a status that a program does not know, so the header tells programs to take it as a failure. A status of the library's is below 1000: the others are the programs'.
- **A function's meaning stays.** A new setting gets a function of its own with a default that is the behavior before it: a struct of settings would need its size checked, and every language would have to copy it field by field.
- **`goccia_interface_version` stays as it is in every version**, because it is what a program asks before it knows anything else.

A program that loads the library itself compares `goccia_interface_version()` with `GOCCIA_INTERFACE_VERSION`. To use
something newer when it is there, it looks for the function with `dlsym` or `GetProcAddress`, or compares
`goccia_interface_level()`.
