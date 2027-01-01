# Installing GocciaScript

*For anyone who wants GocciaScript's command-line tools on a machine: what the install commands do, how to install by hand, and how to remove it again.*

## Executive Summary

- **One command** — A script installs the runner, the test runner and the prompt on macOS, Linux and Windows; Homebrew works on macOS and Linux
- **Any version** — The script takes a version and a directory; run it again to upgrade
- **By hand** — Each release has one archive per system, with every tool in it
- **For other languages** — A separate archive has the engine as a shared library with a C header
- **Systems** — macOS and Linux on x64 and arm64, Windows on x64 and x86, and WebAssembly

The commands are on the [Installation page](https://www.gocciascript.dev/installation) and in the [README](../README.md#install).

## What the install script does

It finds out the system and the processor, downloads the release's archive from GitHub, and moves three programs into one directory: `GocciaRunner`, `GocciaTestRunner` and `GocciaREPL`. On Windows, ICU's libraries go there too. It installs nothing else, and running it again replaces the programs with those of the latest release.

| | macOS and Linux | Windows |
|---|---|---|
| The script | [`install`](https://www.gocciascript.dev/install) | [`install.ps1`](https://www.gocciascript.dev/install.ps1) |
| Directory | `/usr/local/bin` | `%USERPROFILE%\bin` |
| Another directory | `INSTALL_DIR` | `$env:GOCCIA_INSTALL_DIR` |
| Another version, or `nightly` | `GOCCIA_VERSION` | `$env:GOCCIA_VERSION` |
| Rights | Uses `sudo` when you cannot write to the directory | Needs none |
| `PATH` | Tells you when the directory is not on it | Adds the directory for your user; open a new terminal |

The variables go before `sh`, not before `curl`:

```sh
curl -fsSL https://www.gocciascript.dev/install | GOCCIA_VERSION=0.21.0 INSTALL_DIR=~/.local/bin sh
```

`GocciaRunner` has no option that prints its version. A script can print it, before the runner's own two lines:

```sh
echo 'console.log(Goccia.version);' | GocciaRunner
```

To remove GocciaScript, delete the files in that directory whose names start with `Goccia`, and on Windows those that start with `icu` too. With Homebrew, run `brew uninstall gocciascript`.

## What it runs on

<!-- search: platforms, operating systems, processor architecture, deployment -->
- **macOS** — On Apple silicon and Intel
- **Linux** — With glibc, 2.29 or later on x64 and 2.17 or later on arm64. The programs do not start on Alpine, which uses musl. HTTPS needs the system's OpenSSL, and `Intl` uses the system's ICU where there is one
- **Windows** — On x64, and on x86 with a processor that has SSE2: a Pentium 4, an Athlon 64 or later ([ADR 0191](adr/0191-fpc-i386-builds-compute-doubles-in-sse2.md))

## Install from an archive

Each [release](https://github.com/frostney/GocciaScript/releases) has an archive for each system, named `gocciascript-<version>-<system>-<processor>`. It unpacks into one directory of that name. For macOS, Linux and Windows, that holds:

- `GocciaRunner`, which runs scripts, and `GocciaScriptLoaderBare`, which runs one on the engine alone, without `console`, timers, web APIs and imports
- `GocciaTestRunner`, `GocciaBenchmarkRunner` and `GocciaREPL`
- `GocciaBundler`, which compiles a script to bytecode
- `GocciaTest262Runner` and `GocciaFuzzHarness`, which test the engine itself
- the directories `tests`, `fixtures`, `benchmarks` and `examples`
- on Windows, the ICU libraries for `Intl`, and their license
- the licences of GocciaScript and of what it contains

The WebAssembly archive has the same directories, two modules, `GocciaRunner.wasm` and `GocciaTestRunner.wasm`, and the data for `Intl` in `icu`.

Releases before 0.14 have `GocciaScriptLoader` in place of `GocciaRunner`.

On macOS, on Apple silicon:

```sh
curl -fsSLO https://github.com/frostney/GocciaScript/releases/download/0.21.0/gocciascript-0.21.0-macos-arm64.zip
unzip -oq gocciascript-0.21.0-macos-arm64.zip
sudo mkdir -p /usr/local/bin
sudo mv gocciascript-0.21.0-macos-arm64/Goccia* /usr/local/bin/
```

On Linux, on x64:

```sh
curl -fsSLO https://github.com/frostney/GocciaScript/releases/download/0.21.0/gocciascript-0.21.0-linux-x64.tar.gz
tar xzf gocciascript-0.21.0-linux-x64.tar.gz
sudo mv gocciascript-0.21.0-linux-x64/Goccia* /usr/local/bin/
```

On Windows, in PowerShell. Keep the programs and the `icu` files in one directory, since `Intl` loads its data from there:

```powershell
Invoke-WebRequest https://github.com/frostney/GocciaScript/releases/download/0.21.0/gocciascript-0.21.0-windows-x64.zip -OutFile gocciascript.zip
Expand-Archive -Force gocciascript.zip -DestinationPath .
$bin = "$env:USERPROFILE\bin"
New-Item -ItemType Directory -Force $bin | Out-Null
Move-Item -Force gocciascript-0.21.0-windows-x64\Goccia*.exe, gocciascript-0.21.0-windows-x64\icu* $bin
$path = [Environment]::GetEnvironmentVariable("Path", "User")
if (($path -split ";") -notcontains $bin) { [Environment]::SetEnvironmentVariable("Path", (($path, $bin | Where-Object { $_ }) -join ";"), "User") }
```

Open a new terminal after it, which has the new `PATH`.

### When a browser downloaded it on macOS

A browser marks what it downloads, and macOS refuses to start a marked program that Apple has not checked. GocciaScript's programs are not submitted to Apple. Remove the mark from the unpacked directory:

```sh
xattr -dr com.apple.quarantine gocciascript-0.21.0-macos-arm64
```

`curl`, the install script and Homebrew set no mark.

## The shared library

<!-- search: libgoccia, C header, DLL, dylib, so, embed from Rust, C#, Nim -->
A program in C, or in a language that calls C, uses the engine as a shared library. It has archives of its own, named `libgoccia-<version>-<system>-<processor>`, for macOS, Linux and Windows. The first release that has them is 0.25.0, and [the nightly builds](https://github.com/frostney/GocciaScript/releases/tag/nightly) have them too. They hold:

- `include/goccia.h`, the [header](../source/library/goccia.h), which describes every function
- `examples`, with programs in C, Rust, C# and Nim
- `lib`, with the library on macOS and Linux and, on Windows, `goccia.lib` for the linker
- `bin`, on Windows, with `goccia-1.dll` and the ICU libraries for `Intl`, which stay in one directory
- the licences of GocciaScript and of what it contains

[Your First Program with libgoccia](libgoccia-tutorial.md) goes from the download to a script that calls your function, with the commands for each system. [Embedding with libgoccia](libgoccia.md) explains the rest, and [the reference](libgoccia-reference.md) has every function.

The number in the library's file name is [the interface's own](contributing/library-interface.md#numbers). It is not GocciaScript's version, and changes when a program has to be compiled again.

## Build it from source

[Build from source](../README.md#build-from-source) in the README has the commands for macOS, Linux and Windows. They install the compiler that the repository pins.

## Related documents

- [Your First GocciaScript Program](tutorial.md) — from hello world to a program of several files
- [WebAssembly](webassembly.md) — the runner as a module, in Wasmtime, a browser or another host
- [Embedding the Engine](embedding.md) — GocciaScript inside your own Pascal program
- [Embedding with libgoccia](libgoccia.md) — the same for C and languages that call C
- [Build System](build-system.md) — every target and option of a build from source
