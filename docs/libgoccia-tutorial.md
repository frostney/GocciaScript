# Your First Program with libgoccia

<!-- search: C tutorial, embed from C, Rust, C#, Nim, shared library example, hello world, first program -->
*For programmers who want to run JavaScript inside a program that isn't written in Pascal. You start with the download, and at the end a script calls one of your functions.*

## Executive Summary

- **What you need:** a C compiler, and the download for your system. Nothing gets installed
- **What you write:** two small C programs. The first runs a script and prints its result. The second gives the script a function
- **Rust, C# and Nim:** a bigger program for each of them is in the download, ready to build
- **What comes after:** [Embedding with libgoccia](libgoccia.md) covers threads, timers, limits, modules and the rest

## Get the library

Make a directory for this tutorial and open a terminal in it. The commands below download the library for your system and unpack it into a directory called `libgoccia`.

`nightly` is the newest build of the main branch. [Releases](https://github.com/frostney/GocciaScript/releases) have the library from 0.25.0 on, and are the better choice for a program that you ship. To use one, write its number in place of `nightly`.

### Linux

```sh
version=nightly
curl -fsSL "https://github.com/frostney/GocciaScript/releases/download/$version/libgoccia-$version-linux-x64.tar.gz" | tar xz
mv "libgoccia-$version-linux-x64" libgoccia
```

On an ARM processor, write `linux-arm64` in place of `linux-x64`. The library needs [glibc](libgoccia.md#systems), so it doesn't work on Alpine.

### macOS

```sh
version=nightly
curl -fsSLO "https://github.com/frostney/GocciaScript/releases/download/$version/libgoccia-$version-macos-arm64.zip"
unzip -q "libgoccia-$version-macos-arm64.zip"
mv "libgoccia-$version-macos-arm64" libgoccia
```

On an Intel Mac, write `macos-x64` in place of `macos-arm64`. If you have no compiler yet, run `xcode-select --install`.

Download it with `curl` as above. If you use a browser instead, macOS marks the download, and a program with the marked library stops at its start: a window says that `libgoccia.1.dylib` was not opened. Remove the mark before you start a program for the first time, with `xattr -dr com.apple.quarantine libgoccia`. If the window is already there, click Done, run that command and start the program again.

### Windows

```bat
set version=nightly
curl -fsSLO https://github.com/frostney/GocciaScript/releases/download/%version%/libgoccia-%version%-windows-x64.zip
tar xf libgoccia-%version%-windows-x64.zip
ren libgoccia-%version%-windows-x64 libgoccia
```

These commands are for the Command Prompt, not for PowerShell. If you use Microsoft's compiler, open the "x64 Native Tools Command Prompt" that Visual Studio installs. For a 32-bit program, write `windows-x86` in place of `windows-x64`, and open the x86 prompt.

### What is in it

- `include/goccia.h` declares every function, and [the reference](libgoccia-reference.md) describes them.
- `lib` has the library. On Windows it has `goccia.lib` for the linker, and the library itself is in `bin`.
- `examples` has the programs of this page and more, in C, Rust, C# and Nim.

## Run a script

Save this as `hello.c`:

```c
/* Runs the JavaScript that it is given and prints the result */

#include <stdio.h>
#include <stdlib.h>

#include "goccia.h"

/* ends the program with the reason when a call failed */
static void check(goccia_status status, goccia_error **error) {
  const char *name;
  if (status == GOCCIA_OK) return;
  name = goccia_error_name(*error, NULL);
  fprintf(stderr, "%s: %s\n", name[0] ? name : goccia_status_text(status), goccia_error_message(*error, NULL));
  if (goccia_error_line(*error) > 0)
    fprintf(stderr, "    at %s, line %d\n", goccia_error_file(*error, NULL), (int)goccia_error_line(*error));
  exit(1);
}

/* called when a promise fails and the script doesn't handle it */
static goccia_status GOCCIA_CALL rejected(goccia_engine engine, void *data, const goccia_value *reason,
                                          goccia_error **error) {
  char *text;
  goccia_status status = goccia_to_text(engine, *reason, &text, NULL, error);
  (void)data;
  if (status != GOCCIA_OK) return status;
  fprintf(stderr, "a promise failed: %s\n", text);
  goccia_free(text);
  return GOCCIA_OK;
}

int main(int count, char **arguments) {
  goccia_engine engine;
  goccia_error *error;
  goccia_value result;
  char *text;

  if (count != 2) {
    fprintf(stderr, "usage: hello <JavaScript>\n");
    return 2;
  }
  check(goccia_engine_new(NULL, &engine, &error), &error);
  check(goccia_on_unhandled_rejection(engine, rejected, NULL, NULL, &error), &error);

  check(goccia_run(engine, "hello.js", GOCCIA_NUL_TERMINATED, arguments[1], GOCCIA_NUL_TERMINATED,
                   GOCCIA_SOURCE_AUTOMATIC, &result, &error),
        &error);
  check(goccia_to_text(engine, result, &text, NULL, &error), &error);
  printf("%s\n", text);
  goccia_free(text);
  goccia_unref(result);

  /* tells `rejected` of a promise that this program let go of, which goccia_engine_free doesn't */
  check(goccia_run_pending(engine, 0, &error), &error);
  check(goccia_engine_free(engine, &error), &error);
  return goccia_shutdown() == GOCCIA_OK ? 0 : 1;
}
```

Build it on Linux or macOS:

```sh
cc -Ilibgoccia/include hello.c -Llibgoccia/lib -lgoccia -Wl,-rpath,"$PWD/libgoccia/lib" -o hello
```

The part after `-rpath` tells the program where the library is when it runs.

Build it on Windows with Microsoft's compiler:

```bat
cl /nologo /Ilibgoccia\include hello.c libgoccia\lib\goccia.lib
set PATH=%CD%\libgoccia\bin;%PATH%
```

A GCC for Windows, such as the one from MSYS2, takes the same files:

```bat
gcc -Ilibgoccia/include hello.c libgoccia/lib/goccia.lib -o hello.exe
set PATH=%CD%\libgoccia\bin;%PATH%
```

`PATH` is where Windows looks for the library. Now give the program some JavaScript. On Windows, leave out the `./`.

```sh
./hello "6 * 7"
```

```text
42
```

Here is what the program does:

1. `goccia_engine_new` makes an engine. The engine belongs to the thread that made it, and all other calls have to come from that thread.
2. `goccia_on_unhandled_rejection` tells the library which function to call when a promise fails and the script doesn't handle it. Without it, you wouldn't hear of that error.
3. `goccia_run` runs the JavaScript and gives you the value of its last expression.
4. `goccia_to_text` turns that value into text. The text is yours, so you free it with `goccia_free`. The value is yours as well, and `goccia_unref` lets go of it.
5. `goccia_run_pending` does what is left. With 0 it doesn't wait. Here it is for a promise that failed and that your program has let go of: this call tells your function about it.
6. `goccia_engine_free` ends the engine, and `goccia_shutdown` ends the threads that the library started.

Nearly every call returns a status and takes a `goccia_error **`. `check` looks at both.

## Give the script a function

The next program is a shop. Its script can ask for prices with `price("tea")`, and the prices are in your C code. Copy `hello.c` to `shop.c` and change three things.

First, include one more header:

```c
#include <string.h>
```

Then write the function, above `main`:

```c
/* price(name) in the script */
static goccia_status GOCCIA_CALL price(goccia_engine engine, void *data, const goccia_value *self,
                                       const goccia_value *arguments, size_t count, goccia_value *result,
                                       goccia_error **error) {
  goccia_status status;
  double euros = 0;
  char *name;
  (void)data;
  (void)self;

  if (count == 0)
    return goccia_throw_error(engine, "TypeError", GOCCIA_NUL_TERMINATED, "price needs a name", GOCCIA_NUL_TERMINATED,
                              error);
  status = goccia_to_text(engine, arguments[0], &name, NULL, error);
  if (status != GOCCIA_OK) return status;
  if (strcmp(name, "tea") == 0) euros = 3.25;
  if (strcmp(name, "cup") == 0) euros = 5.5;
  goccia_free(name);
  if (euros == 0)
    return goccia_throw_error(engine, "RangeError", GOCCIA_NUL_TERMINATED, "the shop doesn't have that",
                              GOCCIA_NUL_TERMINATED, error);
  return goccia_new_number(engine, euros, result, error);
}
```

A function for scripts always looks like this. It gets the arguments as values and puts its answer in `result`. `goccia_throw_error` throws an error in the script, and when one of your own calls fails, you return its status.

Last, give the function to the engine. Put this in `main`, before `goccia_run`, and add `function` to the variables, as in `goccia_value function, result;`:

```c
check(goccia_new_function(engine, "price", GOCCIA_NUL_TERMINATED, 1, price, NULL, NULL, &function, &error), &error);
check(goccia_define_global(engine, "price", GOCCIA_NUL_TERMINATED, function, &error), &error);
goccia_unref(function);
```

`goccia_define_global` makes it a constant that every script on this engine can see.

The finished file is in the download, at `libgoccia/examples/c/shop.c`. It also calls the script `shop.js`, which is the name you'll see in its errors. Build it like the first program:

```sh
cc -Ilibgoccia/include libgoccia/examples/c/shop.c -Llibgoccia/lib -lgoccia -Wl,-rpath,"$PWD/libgoccia/lib" -o shop
```

```bat
cl /nologo /Ilibgoccia\include libgoccia\examples\c\shop.c libgoccia\lib\goccia.lib
```

```bat
gcc -Ilibgoccia/include libgoccia/examples/c/shop.c libgoccia/lib/goccia.lib -o shop.exe
```

Then let a script do some shopping:

```sh
./shop "price('tea') + 2 * price('cup')"
```

```text
14.25
```

## When something goes wrong

Ask for something that the shop doesn't have. The `RangeError` that your function throws goes through the script and comes back to you as the error of `goccia_run`:

```sh
./shop "price('coffee')"
```

```text
RangeError: the shop doesn't have that
    at shop.js, line 1
```

The script can catch it, like any other error:

```sh
./shop "try { price('coffee') } catch (error) { 'Sorry, ' + error.message }"
```

```text
Sorry, the shop doesn't have that
```

A promise that fails is different, because `goccia_run` itself went well. This is where the callback comes in:

```sh
./shop "Promise.reject(new Error('the shop is closed'))"
```

```text
[object Promise]
a promise failed: Error: the shop is closed
```

The first line is the result of the script, which is the promise itself. While your program holds it, it can still ask what became of it, so the callback comes only after `goccia_unref`.

## The same in Rust, C# and Nim

The download has a bigger version of the shop for three more languages, and for C too. It calls functions of the script, handles an error, and waits for a timer and a promise. Each program has a small layer that lets go of values and turns errors into the language's own, so you can start from that.

They need to know where the library is. On Linux and macOS:

```sh
export GOCCIA_DIR="$PWD/libgoccia"
```

On Windows:

```bat
set GOCCIA_DIR=%CD%\libgoccia
```

### Rust

With that layer, giving the script a function looks like this:

```rust
script.define("price", |engine, arguments| {
    let name = arguments.first().ok_or("price needs a name")?;
    match to_text(engine, *name).map_err(|failure| failure.message)?.as_str() {
        "tea" => Ok(3.25),
        "cup" => Ok(5.5),
        name => Err(format!("no price for {name}")),
    }
})?;
```

Run it with [Cargo](https://doc.rust-lang.org/cargo/getting-started/installation.html):

```sh
cargo run --manifest-path libgoccia/examples/rust/Cargo.toml
```

```text
the script ends with 42
tea and a cup cost 8.75
checkout.js, line 1: TypeError: no price for milk
2 items, 8.75 euros
nobody handled TypeError: no price for milk
```

### C\#

```csharp
script.Define("price", (engine, arguments) =>
{
    if (arguments.Length == 0) throw new ArgumentException("price needs a name");
    return Script.ToText(engine, arguments[0]) switch
    {
        "tea" => 3.25,
        "cup" => 5.5,
        var name => throw new ArgumentException($"no price for {name}"),
    };
});
```

Run it with the [.NET 10 SDK](https://dotnet.microsoft.com/download). It prints the same lines:

```sh
dotnet run --project libgoccia/examples/csharp
```

### Nim

```nim
script.define "price", proc (engine: Engine, arguments: openArray[Value]): float =
  if arguments.len == 0: raise newException(ValueError, "price needs a name")
  case engine.text(arguments[0])
  of "tea": 3.25
  of "cup": 5.5
  else: raise newException(ValueError, "no price for " & engine.text(arguments[0]))
```

Run it with [Nim](https://nim-lang.org/install.html) 2. It prints the same lines:

```sh
nim c -r libgoccia/examples/nim/checkout.nim
```

The Rust and C# programs are tested on Linux, macOS and Windows, and the Nim program on Linux.

## Where to go on

Your program ends as soon as the script has run, so a script that starts a timer doesn't see it fire. [Timers and promises](libgoccia.md#timers-and-promises) shows the loop that runs what is left. The guide also covers:

- [who owns what](libgoccia.md#who-owns-what), and how to keep a value
- [threads](libgoccia.md#threads), and what to do in a program that uses `async`
- [limits](libgoccia.md#limits) for scripts that you don't trust

## Related documents

- [Embedding with libgoccia](libgoccia.md): the guide
- [libgoccia Reference](libgoccia-reference.md): every function
- [Language](language.md): what a script can use, and what is off by default
