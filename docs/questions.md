# Questions and Answers

*For anyone deciding whether GocciaScript fits: short answers, each with the page that has the details.*

## Executive Summary

- **What it is** — A JavaScript engine to embed: your application chooses the language features, what a script can reach, and its limits
- **Language** — Core ECMAScript, with old forms off by default; TypeScript and JSX run without a build step
- **Around it** — A part of Node.js's API, many web APIs, and a test runner with Vitest's API
- **Status** — In production, and pre-1.0: pin a version

## What is GocciaScript for?

It adds JavaScript to an application. The application embeds the engine, chooses which globals and modules a script sees, grants what it may reach, and sets its limits. The sandbox mode of `GocciaRunner`, made for code that AI agents write, is an example of such a host. See [Embedding the Engine](embedding.md) for Pascal, [Embedding with libgoccia](libgoccia.md) for other languages, and [Vision](../VISION.md).

## Is it only a subset of JavaScript?

No. GocciaScript implements core ECMAScript, and it aims to pass all of test262, the official test suite, in strict and in non-strict mode. It also follows TC39 proposals, some from stage 1 on.

Older forms such as `var`, `function` declarations, `==` and `while` are off by default. Each has a switch of its own: a command-line flag, a config key, or a field of `Engine.Profile` in a program that embeds the engine. There are no presets. [Language Tables](language-tables.md#recommended-profile-compatibility-paths) lists every form with its switch.

## How compatible is it with ECMAScript?

The [compatibility page](https://www.gocciascript.dev/compatibility) shows the latest test262 result on the main branch, by area. test262 also runs on every pull request that changes the engine. [test262](test262.md) explains how the results are counted.

## Can it run TypeScript or JSX?

Yes. It runs `.js`, `.jsx`, `.ts`, `.tsx`, `.mjs` and `.mts` files as they are. Types are read and then ignored, as the TC39 Type Annotations proposal describes. JSX becomes calls to `createElement`, which your code supplies. Namespaces run as the code that `tsc` makes of them. Constructor parameter properties are not supported; [Type Annotations](type-annotations.md#not-supported) has the list.

## Does it check types?

Not before a run: use `tsc` for that. With `--strict-types` the engine checks supported annotations while the script runs. See [Type Annotations](type-annotations.md).

## Is it compatible with Node.js?

In part. It has `node:async_hooks`, it finds ES modules in `node_modules` when you allow it, and its sandbox has an `fs` module with Node's methods over a virtual filesystem, so a script never reaches your real files through it. It does not load CommonJS.

GocciaScript adds a Node.js or Web API when it fits the project and no package can provide it. What a package can provide is left to packages. See [Module Resolution](module-resolution.md) and [Sandbox Modules](built-ins.md#sandbox-modules).

## Is it a browser runtime?

No. It has no DOM, no Web Workers and no storage APIs. Some web APIs are there, such as `fetch`, `URL`, `TextEncoder`, `Blob` and `AbortController`. The ones React needs to render on a server, such as `MessageChannel`, `ReadableStream` and `crypto`, are planned. See [Built-in Objects](built-ins.md).

## Can I run my Vitest tests on it?

Often. `GocciaTestRunner` has the test API of Vitest and Jest: `describe`, `test`, `expect`, hooks and mocks. How it compares values is checked against a pinned Vitest release. A test that imports `vi` from `"vitest"` gets a built-in version of it with most of its members, and a member that is missing throws an error with its name. It is not yet a complete replacement. [Test Framework API](testing-api.md) lists what is there and what differs.

## How does the sandbox work?

`GocciaRunner` copies the files you name into a filesystem in memory and runs the script there. The script has no access to your files, your processes, native libraries or the network, except for hosts you allow. Afterwards you can print what it changed as a diff. Only files copied with `--copy-rw` are written back, and only after a run that succeeded. See [Running Code You Don't Trust](sandbox.md).

## Is it ready for production?

It runs in production as the engine behind [Shotcup](https://shotcup.dev)'s hosted sandboxes, where every run gets a fresh engine with limits. More than 40,000 JavaScript tests run on every change to the engine, and it is fuzzed and run under memory checkers every night. See [Testing](testing.md).

It is pre-1.0. The host API and the command-line flags can change between releases, so pin a version and read the [changelog](../CHANGELOG.md) before you upgrade. The sandbox reduces what a script can reach, but nobody outside the project has audited it; [Vision](../VISION.md) says more about that.

## Can I use it from C, Rust, C# or another language?

<!-- search: libgoccia, C++, Go, Python, .NET, FFI, bindings, language support -->
Yes, from any language that can call C. `libgoccia` is the engine as a shared library with a C header, for macOS, Linux and Windows. It is in the releases from 0.25.0 on, and in the nightly builds. You can start from programs in C, Rust, C# and Nim, and other languages need declarations of their own for its functions. See [Your First Program with libgoccia](libgoccia-tutorial.md).

## Can I use it in a program that uses async?

<!-- search: async await, Tokio, Task, threads, event loop -->
Yes, with a thread for the engine. An engine never leaves the thread that made it, so your program sends its calls to that thread and awaits the answers. [Programs that use async](libgoccia.md#programs-that-use-async) has this for C# and Tokio. In Pascal, a host can [run the engine in steps](running-in-steps.md) from its own loop.

## Which compilers does it support?

<!-- search: Free Pascal, fpc -->
Free Pascal builds every binary, and a program that compiles the engine in needs it. A program in another language uses [the shared library](libgoccia.md), with its own compiler. Delphi support is planned for a later release. See [Build System](build-system.md).

## What does it need on my machine?

<!-- search: dependencies, shared library, DLL, runtime -->
Nothing besides its own file: the compiler, the virtual machine and the garbage collector are its own, with no other engine underneath. The engine itself comes as source that a Free Pascal program compiles in, and as [a shared library](installation.md#the-shared-library) for programs in other languages. HTTPS on Linux uses the system's OpenSSL, and `Intl` takes its locale data from the system's ICU library where there is one. There are builds for macOS and Linux on x64 and arm64, for Windows on x64 and x86, and for WebAssembly. See [WebAssembly](webassembly.md).

## How do I try it?

Open the [playground](https://www.gocciascript.dev/playground) in your browser, or [install the command-line tools](https://www.gocciascript.dev/installation) and follow the [tutorial](tutorial.md).

## Related documents

- [Embedding the Engine](embedding.md) — the API for Pascal applications
- [Embedding with libgoccia](libgoccia.md) — the API for C and languages that call C
- [Permissions](permissions.md) — what a script may reach, and its limits
- [Language](language.md) — the language, form by form
