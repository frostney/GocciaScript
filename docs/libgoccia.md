# Embedding with libgoccia

<!-- search: embed from C, C++, Rust, C#, .NET, Go, Nim, Swift, FFI bindings, shared library, DLL, dylib, so, C API guide -->
*For programmers who run JavaScript inside a program in C, or in a language that calls C. If you haven't used the library yet, start with [the tutorial](libgoccia-tutorial.md). A Pascal program [compiles the engine in](embedding.md) instead.*

## Executive Summary

- **An engine stays on one thread:** the thread that made it. From another thread you can only wake it, stop a call and let go of values
- **You decide what a script gets:** by default it has the language and its built-ins, and no files, no network and no console output
- **You run what is left:** timers and `fetch` go on only while your program calls `goccia_run_pending`
- **Every failure has a status:** after any of them you can go on using the engine, a limit included
- **Limits hold for each call:** the time and the instructions start again with every call into the engine, so your program also decides how long a script may go on in all

## Systems

<!-- search: platforms, glibc version, Alpine, musl, ARM, 32-bit -->
| System | Processor | Archive |
|---|---|---|
| Linux with glibc 2.29 or later | x64 | `linux-x64.tar.gz` |
| Linux with glibc 2.17 or later | arm64 | `linux-arm64.tar.gz` |
| macOS | Apple silicon | `macos-arm64.zip` |
| macOS | Intel | `macos-x64.zip` |
| Windows | x64 | `windows-x64.zip` |
| Windows, for 32-bit programs | x86 with SSE2 | `windows-x86.zip` |

Alpine Linux isn't supported, because it uses musl in place of glibc. Two parts of the engine use what the system has: `fetch` needs OpenSSL for HTTPS on Linux, and `Intl` takes its data from ICU. On Windows, ICU is in the download. Elsewhere it is the system's, and [Intl](built-ins-intl.md) says what a script gets without it.

The library is in every release from 0.25.0 on, and in [the nightly builds](https://github.com/frostney/GocciaScript/releases/tag/nightly).

On Linux x64 the engine compiles code that runs often to machine code. On the other systems, an interpreter runs everything, with the same results. To switch the compiler off, set the environment variable `GOCCIA_JIT` to `0` before the program starts. [`goccia_uses_jit`](libgoccia-reference.md#goccia_uses_jit) tells you whether an engine uses it.

## The life of an engine

```mermaid
flowchart LR
  config["goccia_config_new\nlimits and permissions"] --> engine["goccia_engine_new\non this thread"]
  engine --> give["functions, modules\nand callbacks"]
  give --> run["goccia_run\ngoccia_call"]
  run --> left{"Is work left?"}
  left -- yes --> pending["goccia_run_pending"]
  pending --> left
  left -- "no: the next call" --> run
  left -- "no: done" --> free["goccia_engine_free"]
  free --> shutdown["goccia_shutdown\nonce, at the end"]
```

A config has the settings for engines that you make later. The engine copies it, so you can free it at once or use it for more engines. Settings can't change once the engine exists.

An engine keeps its state between calls: what one script puts on `globalThis`, the next one finds. The same goes for the `const`, `let` and `class` at the top of a script, so a script that has one can't run twice: the second time, the name "has already been declared". To run the same code for every event, put it in a function and use `goccia_call`, or run it as a module. For scripts that shouldn't see each other, make an engine for each. A thread can have several.

## Who owns what

<!-- search: memory leak, free, release a value, reference count, handle, lifetime -->
| You get | It is yours until |
|---|---|
| an engine | `goccia_engine_free`, on the engine's thread and before that thread ends |
| a config | `goccia_config_free`. The engines made with it stay |
| a value | `goccia_unref`, or until the scope closes that was open when you got it |
| text or bytes | `goccia_free` |
| an error | `goccia_error_free`. Its texts and its value go with it |
| what a callback is given | your callback returns. Use `goccia_ref` to keep a value longer |

What you give to the library, it copies: text, bytes and configs. A `data` pointer is different, because the library can't copy what it doesn't know. It keeps the pointer and calls your `clean_up` once, when it doesn't need it any more. If the call that should take the pointer fails, the pointer stays yours, and `clean_up` isn't called.

A `goccia_value` names a value of the script and keeps it alive. If you copy the struct, you still have only one hold. `goccia_ref` gives you a second one, and each needs its own `goccia_unref`.

**Scopes** save you most of these calls. Between `goccia_scope_open` and `goccia_scope_close`, the scope holds every value that you get, and closing it lets go of all of them. A callback has a scope of its own. When you think that you forgot a value, `goccia_held_count` says how many are held.

`goccia_unref` works on every thread, and after the engine was freed. So a finalizer in a language with garbage collection can call it at any time.

## Values

<!-- search: convert, string, UTF-16, BigInt, int64, bytes, Uint8Array, JSON, symbol -->
| | Create | Read |
|---|---|---|
| `undefined`, `null`, booleans, numbers | `goccia_new_undefined`, `goccia_new_null`, `goccia_new_boolean`, `goccia_new_number` | `goccia_type_of`, `goccia_to_boolean`, `goccia_to_number` |
| Text | `goccia_new_string` for UTF-8, `goccia_new_string_utf16` | `goccia_to_text`, `goccia_to_utf16` |
| BigInt | `goccia_new_bigint` for 64 bits, `goccia_new_bigint_text` for any size | `goccia_to_int64` for the low 64 bits, `goccia_to_bigint_text` |
| Bytes | `goccia_new_bytes` makes a `Uint8Array` | `goccia_to_bytes`, also for an `ArrayBuffer` and a `DataView` |
| Objects and arrays | `goccia_new_object`, `goccia_new_array` | `goccia_get`, `goccia_get_index`, `goccia_keys`, `goccia_length` |
| A whole tree of data | `goccia_parse_json` | `goccia_to_json` |

Symbols are the exception. You can hold one that a script gives you and use it as a key with `goccia_get_key`, but no function creates one.

JSON is often the shortest way. This makes an array of two strings:

```c
check(goccia_parse_json(engine, "[\"tea\", \"cup\"]", GOCCIA_NUL_TERMINATED, &basket, &error), &error);
```

A string can contain a NUL, and half of a surrogate pair. For the first, use the length that comes with the text. UTF-8 can't have the second, so it becomes U+FFFD there. `goccia_to_utf16` gives you every string exactly as it is.

The conversions follow the rules of the language. `goccia_to_number` turns `" 12 "` into 12, and an object's own `valueOf` can run. When only one type will do, ask `goccia_type_of` first.

## Errors

<!-- search: exception, status code, error handling, stack trace, syntax error -->
Every call that can fail returns a status. There are three kinds:

- **The call was refused** (1 to 15). It is a mistake in how your program uses the library, such as the wrong thread or a value of another engine, or the system had no memory for the call (`GOCCIA_OUT_OF_MEMORY`). A script may already have run by then. [`goccia_error_message`](libgoccia-reference.md#goccia_error_message) says what it is.
- **The script failed** (16 to 999). It threw, didn't compile, reached a limit or was stopped.
- **Your callback gave the status** (1000 and up). The library never makes one of these, so you can use them for your own reasons.

[The reference](libgoccia-reference.md#goccia_status) lists all of them. Treat one that you don't know as a failure, because later versions add some.

For `GOCCIA_THROWN`, the error has the name, the message, the stack, and the file and line where it was made. `goccia_error_value` gives you the value itself, because a script can throw anything.

A script can also fail because it uses a part of the language that is off by default, such as `var`. [`goccia_error_feature`](libgoccia-reference.md#goccia_error_feature) then names the switch that turns it on, for [`goccia_config_set_language`](#the-language). It is empty for any other error, and for the forms of `compat-annex-b`.

The engine goes on after a failure. What is different is the work that was left, such as timers and promises. When the script throws, that work stays. When it reaches a limit or is stopped, the work is dropped. A stop that came before the call began leaves it.

Some errors have no call to come back from: a promise fails, and nothing in the script handles it. Set [`goccia_on_unhandled_rejection`](libgoccia-reference.md#goccia_on_unhandled_rejection) on every engine to hear of these. This callback makes them end the call that ran the script:

```c
/* a promise failed, and the script does not handle it. Its reason ends the call that ran the script */
static goccia_status GOCCIA_CALL rejected(goccia_engine engine, void *data, const goccia_value *reason,
                                          goccia_error **error) {
  (void)data;
  return goccia_throw(engine, *reason, error);
}
```

The callback isn't told of a promise that your program holds, such as the result of `goccia_run` or `goccia_call`, because you can still ask about it with `goccia_promise_result`. Asking handles the failure. If you let go of the promise without asking, the callback hears of it in the engine's next call that runs promise callbacks. `goccia_engine_free` isn't one, so call `goccia_run_pending` with 0 before it. A program that keeps every result and never asks hears nothing.

### A fault in the engine

If the engine finds its own memory damaged, it can't go on, and neither can the process. The library calls the function that you set with [`goccia_on_fault`](libgoccia-reference.md#goccia_on_fault), and then ends the process. Use it to write a last line to a log, and don't call the library in it. A bad memory access is another matter: the library installs no handler for it. It ends your program like a bad access in any other C library, or goes to the handler that your program has.

## Let a script call your code

<!-- search: host function, native function, callback, throw from C, panic, exception -->
[The tutorial](libgoccia-tutorial.md#give-the-script-a-function) has a complete function. Inside one, there are three ways to end:

- **Return `GOCCIA_OK`** with an answer in `result`, or without one for `undefined`.
- **Throw to the script** with `goccia_throw_error`, or `goccia_throw` for any value. The script can catch it.
- **End the script** with `goccia_fail` and a message. No `catch` in the script stops that, and the call that ran the script returns `GOCCIA_CALLBACK_FAILED` with your message.

When a call of yours fails inside the function, return its status with its error. If that is `GOCCIA_THROWN`, the script gets what was thrown, and can catch it. With any other status the script ends:

```c
status = goccia_to_text(engine, arguments[0], &name, NULL, error);
if (status != GOCCIA_OK) return status;
```

An exception, a panic or a `longjmp` must never leave your function. Catch it there and turn it into an error, as the [Rust](../examples/libgoccia/rust/src/script.rs) and [C#](../examples/libgoccia/csharp/Script.cs) examples do.

Inside your function you can call the script again with `goccia_call`. You can't run another script on the same engine, or free it: those calls are `GOCCIA_REFUSED` until the outer one has returned. The time that your function takes counts for the script's time limit.

To connect one of your own objects with an object of the script, use `goccia_attach`. `goccia_attached` gives you the pointer back, and NULL for an object that isn't yours, so a script can't pass you a wrong one.

## Threads

<!-- search: multithreading, thread pool, thread-safe, finalizer, fork, coroutine, fiber, green thread, ucontext -->
An engine belongs to the thread that made it. A call for it from another thread returns `GOCCIA_WRONG_THREAD` and does nothing. Only these three are allowed on every thread:

- `goccia_wake` ends a wait in `goccia_run_pending`.
- `goccia_stop` ends a call that is running ([Limits](#limits)).
- `goccia_unref` lets go of a value.

The functions that take neither an engine nor a value, such as `goccia_free`, work on every thread too.

Engines on different threads run at the same time and share nothing. Free an engine on its own thread, before that thread ends. In a thread pool you don't choose the thread, so don't keep an engine there. Give it a thread of its own.

After `fork`, the child process has none of the library's threads. Use the library in the parent only, or start a new program with `exec`.

**Coroutines and fibers:** a call can also run on the stack of a coroutine or a fiber, as long as it is on the engine's thread. Three things are up to you:

- **The stack** is 128 KiB or larger. Outside Windows, nobody may access the page directly below it (`mprotect` with `PROT_NONE`). Without that page, calls such as `goccia_run` and `goccia_call` return `GOCCIA_REFUSED`. The library can't always tell that the page is missing, and then a deep recursion in a script can write over other memory. On Linux, the library needs `/proc` for this.
- **On Windows,** the stack is a fiber's. Make it with `CreateFiberEx`, which takes the full size. The size that you give `CreateFiber` is only the part that is committed at first.
- **The order:** the calls on one thread end in the reverse order of their start. If you switch to another stack inside a callback, let every call that you start there return before the callback goes on. A callback that returns too early ends the process.

The exact rules are in [the reference](libgoccia-reference.md#rules-for-every-call).

## Timers and promises

<!-- search: event loop, setTimeout, async function, await, pending work, fetch -->
`goccia_run` and `goccia_call` run the script and the promise callbacks that are ready, and then return. A timer, a `fetch` or a promise of yours that isn't settled is still left. Call this until it gives 0, and nothing is left:

```c
/* waits for the next timer or promise, and runs its callbacks. It gives 0 when there is none to wait for */
static int run_next(goccia_engine engine) {
  goccia_error *error;
  goccia_pending left;
  check(goccia_pending_state(engine, &left, NULL, &error), &error);
  if (left != GOCCIA_PENDING_WORK) return 0;
  check(goccia_run_pending(engine, -1, &error), &error);
  return 1;
}
```

`goccia_run_pending` waits until something is ready, runs it and returns. Call it from your own loop if you have one: with 0 it doesn't wait at all, and with a number of milliseconds it waits at most that long. `goccia_pending_state` can tell you how long it is until the next timer. An error in a timer comes back from `goccia_run_pending`, one for each call, and the other work stays.

Timers fire in real time. In [a deterministic engine](libgoccia-reference.md#goccia_config_set_deterministic) they don't wait, and every run is the same.

**To give the script an answer later,** make a promise with `goccia_promise_new`, return it from your function, and keep the settler with `goccia_ref`. When the answer is there, call `goccia_promise_resolve` on the engine's thread. If another thread has the answer, that thread calls `goccia_wake`, and the engine's thread does the rest. Such a promise counts as work that is left, and with -1 `goccia_run_pending` waits for it until something wakes it. So look for new answers after each `goccia_run_pending`.

**To get the result of an async function,** call it and ask `goccia_promise_result` for the promise after each `goccia_run_pending`. [`checkout.c`](../examples/libgoccia/c/checkout.c) does that.

**A module can stop half-way.** When `goccia_pending_state` gives `GOCCIA_PENDING_WAITING`, a module's top-level `await` waits for something that nothing in the engine can bring about any more, only a call of yours. If you have no such call to make, the module didn't run to its end. `goccia_run` has returned `GOCCIA_OK` for it, so check for this state when it matters to you. It is the state of the whole engine: while one module waits, it stays, also after another module ran to its end.

## Programs that use async

<!-- search: async await, Task, Tokio, event loop, ASP.NET, web server, thread affinity -->
In C#, the code after an `await` can continue on another thread. A Tokio task can move between threads as well. An engine can't. So start one thread for the engine, send it the calls, and `await` the answers.

[`csharp-await`](../examples/libgoccia/csharp-await/Kitchen.cs) is a program with such a thread. Calling a script then looks like any other async code:

```csharp
using (var kitchen = new ScriptThread("recipes.js", Recipes))
{
    // the tea waits for the water, so both calls are open in the engine at the same time
    var tea = kitchen.Call("makeTea", """{ "cups": 2 }""");
    Console.WriteLine(await kitchen.Call("boilWater", """{ "minutes": 3 }"""));
    Console.WriteLine(await tea);
    try
    {
        await kitchen.Call("makeTea", """{ "cups": 0 }""");
    }
    catch (ScriptException thrown)
    {
        Console.WriteLine(thrown.Message);
    }
}
```

The engine's thread takes the calls from a queue. For each one it calls the script's function and keeps the promise. Then it asks what became of the promises, and waits for the script's timers, or for the next call:

```csharp
while (!ending)
    if (!Turn(script)) arrived.WaitOne();
```

```csharp
// begins the calls that have arrived, answers those that are done, and waits for the script's next timer or fetch.
// It gives false when there is none
private bool Turn(Script script)
{
    while (orders.TryDequeue(out var order))
        try
        {
            using var argument = script.Json(order.Json);
            using var function = script.Global(order.Function);
            order.Promise = script.Call(function, argument);
            begun.Add(order);
        }
        catch (ScriptException thrown)
        {
            order.Answer.TrySetException(thrown);
            Failed(thrown);
        }
    foreach (var order in begun)
        if (Answered(script, order))
        {
            begun.Remove(order);
            return true; // an object's own toString can have settled the promise of another call
        }
    try
    {
        return script.RunNext();
    }
    catch (ScriptException thrown)
    {
        Console.Error.WriteLine(thrown.Message);
        Failed(thrown);
        return true;
    }
}
```

It can wait in two places, so whoever adds a call to the queue ends both waits:

```csharp
// the thread waits in goccia_run_pending while the script has a timer or a fetch, and for `arrived` otherwise
private void Wake()
{
    arrived.Set();
    goccia_wake(engine);
}
```

A wake isn't lost when nothing waits yet. It ends the next wait instead.

With `GOCCIA_DIR` set as in [the tutorial](libgoccia-tutorial.md#the-same-in-rust-c-and-nim), run it like this:

```sh
dotnet run --project libgoccia/examples/csharp-await
```

```text
the water is hot
the tea is ready, 2 cups
RangeError: how many cups of tea?
```

Every call gets one answer: the result, the script's error, or the limit that ended it. A limit drops the work of all calls, so all of them get that answer. A call that is still open when the program disposes of `kitchen` is cancelled.

In Rust with Tokio, it is the same design. Start the thread with `std::thread::spawn` and make the engine in it. Send the calls through a `std::sync::mpsc` channel, each with a `tokio::sync::oneshot` sender for its answer. After every send, call `goccia_wake` with the engine's number, and `await` the receiver.

## Limits

<!-- search: timeout, runaway script, infinite loop, memory limit, quota, stop a script, cancel -->
By default a script can run for as long as it wants. If you didn't write it, set limits. This config is for such scripts:

```c
check(goccia_config_new(&config, &error), &error);
check(goccia_config_set_time_limit(config, 1000, &error), &error);
check(goccia_config_set_memory_limit(config, 32 * 1024 * 1024, &error), &error);
check(goccia_config_set_memory_files(config, 16 * 1024 * 1024, 4096, &error), &error);
check(goccia_config_allow(config, GOCCIA_CAPABILITY_NET, "GET api.example.com", GOCCIA_NUL_TERMINATED, &error), &error);
check(goccia_config_set_language(config, "compat-while-loops", GOCCIA_NUL_TERMINATED, 1, &error), &error);
check(goccia_engine_new(config, &engine, &error), &error);
goccia_config_free(config);
```

- **Time** and **instructions** count for each call into the engine, and start again with the next one. The time that you spend between calls doesn't count, and neither does the wait in `goccia_run_pending`. So a script that sets one timer after the other never reaches them.
- **Memory** counts for the whole life of the engine. At the limit, the script gets a `RangeError`. If it doesn't catch that, the call returns `GOCCIA_THROWN`, as for any other error, and the timers stay. If it does, it can go on after it lets go of something. One that keeps asking without letting go of anything ends with `GOCCIA_MEMORY_LIMIT`. One that builds something too big again and again, and drops it each time, goes on, so set a time limit as well. Without a memory limit of yours, it is half of the memory that the machine has or the process may use, at most 8 GiB, or 700 MB in a 32-bit program.
- **Files in memory** have a limit of their own, because the memory limit doesn't count them.

**How long a script may go on in all** is up to your program. This runs one with everything it leaves, for about two seconds:

```c
/* runs a script and everything it leaves to do, such as timers, for about two seconds in all. The config's time limit is
   for one call, so it never ends a script that sets one timer after the other */
static goccia_status run(goccia_engine engine, const char *name, const char *source, goccia_error **error) {
  const time_t end = time(NULL) + 2;
  goccia_pending left;
  goccia_status status = goccia_run(engine, name, GOCCIA_NUL_TERMINATED, source, GOCCIA_NUL_TERMINATED,
                                    GOCCIA_SOURCE_AUTOMATIC, NULL, error);
  while (status == GOCCIA_OK) {
    int seconds = (int)(end - time(NULL));
    status = goccia_pending_state(engine, &left, NULL, error);
    if (status != GOCCIA_OK || left != GOCCIA_PENDING_WORK) return status;
    if (seconds <= 0) return goccia_fail("the script took too long", GOCCIA_NUL_TERMINATED, error);
    status = goccia_run_pending(engine, 1000 * seconds, error);
  }
  return status;
}
```

Free the engine after that, and the work that is left goes with it.

The library can't see the memory that your program takes because of a script, for example when you keep its console output. [`goccia_charge_host_memory`](libgoccia-reference.md#goccia_charge_host_memory) counts it against the engine's limit. [Console output](#console-output) shows how.

**To stop a call yourself,** for example when the user presses a button, take a ticket with `goccia_make_stoppable` before the call. Any thread can then use it with `goccia_stop`, and the call returns `GOCCIA_STOPPED`. A ticket is for one call only, so a stop that comes too late can't hit the next one. In a loop like the one above, take a new ticket before each call. A stop between two calls does nothing then, so set a flag of your own before `goccia_stop`, and look at it after you take each ticket. Free the engine if the script must not go on: a stop that came before the call leaves its timers.

### The memory of an engine

<!-- search: memory per engine, many engines, Windows memory, committed memory, out of memory -->
An engine takes memory before its script asks for any. This matters most on Windows, when your program keeps many engines:

| | Each engine | More after its deepest possible call |
|---|---|---|
| Windows | about 18 MB | about 17 MB |
| Windows, 32-bit program | about 17 MB | about 16 MB |
| Linux and macOS | 3 to 5 MB | what the call uses |

- An engine keeps the memory of its deepest call until you free it.
- A 32-bit program on Windows can have at most 21 engines at a time, because each one reserves the addresses for its deepest call from the start.
- When Windows has no more memory, the call returns `GOCCIA_OUT_OF_MEMORY`. You can go on using the engine.

## What a script can reach

<!-- search: permissions, sandbox, security, allow network, allow files, capabilities, audit -->
`GocciaRunner` prints a script's console output and lets it import the files of its project. An engine in your program does neither until you say so. A script gets the language and its built-ins, and the rest is off:

| | Default | To allow it |
|---|---|---|
| The machine's files, and imports from them | off | `goccia_config_allow` with `GOCCIA_CAPABILITY_READ` and a directory |
| The network, through `fetch` | off | `GOCCIA_CAPABILITY_NET` and a host, such as `api.example.com` |
| Native libraries | off | `GOCCIA_CAPABILITY_FFI` and a path |
| Console output | off | `goccia_config_set_console`, or [a callback](#console-output) |

`goccia_config_deny` takes something away again, whatever else allows it. Allowing the whole network leaves out private addresses, such as your own machine's. A name such as `localhost` isn't enough for these: add the address, a range of addresses, or `private` for all of them. [Permissions](permissions.md#net-scopes-and-private-ranges) explains the scopes.

Native libraries are a different kind of permission: code in one can do anything that your program can. Don't allow them to a script that you don't trust.

To record what a script asked for, set [`goccia_on_audit`](libgoccia-reference.md#goccia_on_audit). It gets each decision as JSON, allowed or not. This one prints what was denied:

```c
/* prints what a script wanted to reach and may not. Each decision comes as JSON */
static goccia_status GOCCIA_CALL decided(goccia_engine engine, void *data, const char *event, size_t length,
                                         goccia_error **error) {
  (void)engine;
  (void)data;
  (void)length;
  (void)error;
  if (strstr(event, "\"decision\":\"deny\"")) printf("%s\n", event);
  return GOCCIA_OK;
}
```

If you can't record a decision, return another status. The script then ends before it gets anything. [Capability Audit Events](capability-audit.md) lists the fields.

If your program has its own HTTP client, `goccia_set_fetch` lets a function of yours answer the script's requests. Read [its description](libgoccia-reference.md#goccia_set_fetch) first. A client that follows redirects or looks up names itself has to ask `goccia_net_allows` for each of them.

### The language

`goccia_config_set_language` turns the language's switches on and off, such as `compat-while-loops` in the config above. The names are those of `goccia.json`: [Language Tables](language-tables.md#recommended-profile-compatibility-paths) has every form that is off by default with its switch. The defaults are the same as in `GocciaRunner`.

## Console output

<!-- search: console.log, print, capture output, stdout, logging -->
Without a setting, what the script prints is lost. `goccia_config_set_console` sends it to your program's standard output and standard error. To get the lines yourself, set a callback with `goccia_on_console`. This one keeps them:

```c
/* keeps a line. The memory for it counts against the engine's limit, so a script cannot fill this program's memory */
static goccia_status GOCCIA_CALL keep_line(goccia_engine engine, void *data, const char *method, size_t method_length,
                                           const char *line, size_t length, goccia_error **error) {
  struct log *log = data;
  (void)method;
  (void)method_length;
  if (log->length + length + 1 > log->room) {
    size_t room = 2 * (log->length + length + 1);
    char *text;
    goccia_status status = goccia_charge_host_memory(engine, (int64_t)(room - log->room), error);
    if (status != GOCCIA_OK) return status;
    text = realloc(log->text, room);
    if (!text) return goccia_fail("no memory for the log", GOCCIA_NUL_TERMINATED, error);
    log->text = text;
    log->room = room;
  }
  memcpy(log->text + log->length, line, length);
  log->length += length;
  log->text[log->length++] = '\n';
  return GOCCIA_OK;
}
```

It asks for the memory with `goccia_charge_host_memory` before it takes it. When the limit is reached, it returns the failed status, and the script gets a `RangeError` from its `console.log`.

## Modules

<!-- search: import, module loader, virtual module, import from memory, bytecode, gbc, npm -->
A script can import from three places:

- **Your program.** `goccia_define_module` makes a module from an object. This one is imported with `import { currency } from "app:shop"`:

  ```c
  check(goccia_parse_json(engine, "{ \"currency\": \"euros\" }", GOCCIA_NUL_TERMINATED, &shop, &error), &error);
  check(goccia_define_module(engine, "app:shop", GOCCIA_NUL_TERMINATED, shop, &error), &error);
  goccia_unref(shop);
  ```

- **Files.** A relative import, such as `./lib.js`, is a file next to the script. The name that you give to `goccia_run` says where that is. The files are the machine's, if the config allows them, or [the ones in memory](#files-in-memory).
- **A loader.** `goccia_set_module_loader` sets a function that gets every name that nothing else knows, and returns the source. It can also return a promise, for example when the source comes from a database.

There is no search in `node_modules`. Bundle the npm packages that your scripts need, or have the loader find them.

When your whole program comes from a loader, there is no first file. Run the line `import "app:/main.js";` as a module, and the loader is asked for `app:/main.js` and then for everything that this one imports.

`GocciaBundler` compiles a script ahead of time. Run the result with `goccia_run_bytecode`, or return its bytes from a loader. Compile your scripts again when you upgrade, because the format belongs to the version. [Precompiled bytecode modules](bytecode-loading.md) has the details.

## Files in memory

<!-- search: virtual file system, fs module, sandbox, runScript, shell, temporary files -->
`goccia_config_set_memory_files` gives an engine a file system of its own, in memory. The script uses it through the `fs` module, and never sees the machine's files. Your program puts files in before the run and takes the results out after it:

```c
check(goccia_file_write(engine, "/orders.json", GOCCIA_NUL_TERMINATED, (const uint8_t *)ORDERS, strlen(ORDERS),
                        &error),
      &error);
check(run(engine, "/report.mjs", REPORT, &error), &error);
check(goccia_file_read(engine, "/report.txt", GOCCIA_NUL_TERMINATED, &report, &length, &error), &error);
printf("%.*s\n", (int)length, (const char *)report);
```

The script in between reads one and writes the other:

```c
static const char REPORT[] =
    "import { readFileSync, writeFileSync } from 'fs';\n"
    "import { currency } from 'app:shop';\n"
    "const orders = JSON.parse(readFileSync('/orders.json', 'utf8'));\n"
    "const total = orders.reduce((sum, order) => sum + order.price, 0);\n"
    "writeFileSync('/report.txt', `${orders.length} orders, ${total} ${currency}`);\n"
    "console.log('the report is ready');\n";
```

It also gets the modules `goccia`, with a shell and `runScript`, and `goccia:search`. [Sandbox Modules](built-ins.md#sandbox-modules) describes them. Set both limits of [`goccia_config_set_memory_files`](libgoccia-reference.md#goccia_config_set_memory_files) for scripts that you didn't write, since the memory limit doesn't count these files.

[`plugin.c`](../examples/libgoccia/c/plugin.c) puts this page's C parts together. It runs four scripts that it doesn't trust. In the directory of [the tutorial](libgoccia-tutorial.md#get-the-library), on Linux or macOS:

```sh
cc -Ilibgoccia/include libgoccia/examples/c/plugin.c -Llibgoccia/lib -lgoccia -Wl,-rpath,"$PWD/libgoccia/lib" -o plugin
./plugin
```

```text
2 orders, 8.75 euros
it said: the report is ready
the endless one: the config's time limit
{"schemaVersion":1,"kind":"net.fetch","decision":"deny","subject":"example.com","reason":"the net capability does not allow this host","source":{"file":"/curious.mjs","line":1,"column":7}}
the curious one: PermissionDenied: net: example.com
the patient one: the script took too long
```

## Shutting down and unloading

<!-- search: dlclose, FreeLibrary, exit, unload the library, plug-in -->
When you are done, free every engine on its own thread, and then call `goccia_shutdown` once. It ends the threads that the library started, for time limits and requests. It can be called on any thread, and you can use the library again after it.

If your program then exits, that is all. If it unloads the library while it runs, as a program with plug-ins does, keep to this order:

1. Free all engines.
2. Call `goccia_shutdown`, and check that it returns `GOCCIA_OK`. It is `GOCCIA_REFUSED` while an engine is left.
3. Join every other thread that has used the library.
4. Unload it with `dlclose` or `FreeLibrary`, on any thread.

`goccia_shutdown` can take some seconds when a `fetch` still waits for a name server, so don't call it on the thread of a user interface. Don't call it from a `DllMain` or a library's destructor either, where it can wait forever.

If you unload the library without `goccia_shutdown`, it stays in memory. Nothing breaks, but the memory and the threads aren't given back.

## Versions and upgrades

<!-- search: ABI, compatibility, soname, dlopen, LoadLibrary, upgrade, breaking change -->
The interface has a number of its own, apart from GocciaScript's version. It is in the file's name: `libgoccia.so.1`, `libgoccia.1.dylib` and `goccia-1.dll` have version 1.

- **The version** goes up when a program could break. The library then has another file name, so an old program doesn't load it by mistake. Change your program where [the changelog](../CHANGELOG.md) says so, and build it with the new header.
- **The level** goes up when something is added. A program that was built with an older level keeps working with the new library.

GocciaScript is pre-1.0, so the version can go up with any release. Ship the library that you tested with, next to your program.

Check the number when your program starts. If the header is included, C can do it like this:

```c
if (goccia_interface_version() != GOCCIA_INTERFACE_VERSION) {
  fprintf(stderr, "this program is made for version %d of libgoccia's interface, and the library has version %u\n",
          GOCCIA_INTERFACE_VERSION, (unsigned)goccia_interface_version());
  return 1;
}
```

If your declarations are written by hand, as in Rust or C#, put the number next to them and compare it in the same way.

You can also load the library at run time, with `dlopen` or `LoadLibrary`. `GOCCIA_FUNCTIONS` in the header lists every function for that. To use something newer when it is there, look for the function itself, or compare `goccia_interface_level()`.

## Shipping your program

<!-- search: deploy, rpath, distribute, package, codesign, install name -->
- **Linux:** put `libgoccia.so.1` next to your program and link with `-Wl,-rpath,'$ORIGIN'`.
- **macOS:** put `libgoccia.1.dylib` next to your program and link with `-Wl,-rpath,@loader_path`. The library has no developer's signature, so sign it together with your program.
- **Windows:** put everything from `bin` next to your `.exe`. That is `goccia-1.dll` and the ICU libraries, which `Intl` needs.

Add the licences too. `LICENSE` and `THIRD-PARTY-LICENSES.txt` are in the download, and on Windows also `ICU-LICENSE.txt`.

## Related documents

- [Your First Program with libgoccia](libgoccia-tutorial.md): from the download to a script that calls your function
- [libgoccia Reference](libgoccia-reference.md): every type, constant and function
- [Permissions](permissions.md): what a script may reach, and how scopes work
- [Built-in Objects](built-ins.md): what a script has to work with
- [The C Interface's Definition](contributing/library-interface.md): for contributors who change the interface
