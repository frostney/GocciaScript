# Adding a `goccia:` Module

*For contributors adding a module that scripts import as `goccia:<name>` — one worked example, from the native to its tests.*

## Executive Summary

- **What it is** — A module the CLI applications bring with them. A script imports it by name, and it puts nothing on the global object.
- **Two parts** — A prelude in JavaScript holds the exports and checks what a script passes. Natives in Pascal do what JavaScript cannot, or does too slowly.
- **Behind a switch at first** — A new module starts as `--experimental-<name>`, so that its exports can still change.
- **Tests in two places** — The exports under `tests/built-ins/Goccia/<name>/`, and a tripwire test that the prelude calls nothing a script can replace.
- **Checklist included** — The [last section](#checklist) lists every file the example touches.

The example adds `goccia:checksum`, which computes the Adler-32 checksum of some bytes. It is not in the engine. Following every step gives a module that builds and passes its tests.

```javascript
import { adler32, adler32Bytes } from "goccia:checksum";

const bytes = new TextEncoder().encode("Wikipedia");
adler32(bytes);      // 300286872
adler32Bytes(bytes); // Uint8Array [17, 230, 3, 152]
```

Is the module your program's own, and not the engine's? Then nothing here needs to change: give it to the engine as a [virtual module](virtual-modules.md) or as [a module from an object](embedding.md#a-module-from-an-object).

## Write the Natives

The natives go into `source/engine/Goccia.HostAPI.pas`, before `HostNatives`:

```pascal
{ ---- checksums (goccia:checksum) ---- }

{ adler32(data, previous): RFC 1950's Adler-32 of the bytes a buffer or a view shows, going on from previous }
function Host_Adler32(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
const
  MODULUS = 65521;   { the largest prime below 2^16 }
  CHUNK_BYTES = 65536;
var
  Data: PByte;
  Len, Done, ChunkEnd: Int64;
  Sum, SumOfSums: Cardinal;
begin
  if ReadBytesOf(Arg(Args, Argc, 1), Data, Len) <> brRead then
    Exit(ThrowTypeError('adler32 expects an ArrayBuffer, a typed array or a DataView'));
  Sum := ArgInt(Args, Argc, 2) and $FFFF;
  SumOfSums := (ArgInt(Args, Argc, 2) shr 16) and $FFFF;
  Done := 0;
  while Done < Len do
  begin
    ChunkEnd := Min(Done + CHUNK_BYTES, Len);
    if not PollInstructionUnits(ChunkEnd - Done) then Exit(False);
    { the poll can collect, and a collection moves bytes }
    ReadBytesOf(Args[1], Data, Len);
    while Done < ChunkEnd do
    begin
      Sum := (Sum + Data[Done]) mod MODULUS;
      SumOfSums := (SumOfSums + Sum) mod MODULUS;
      Inc(Done);
    end;
  end;
  Res := MkNumber(Int64(SumOfSums) shl 16 or Sum);
  Result := True;
end;

{ checksumBytes(checksum): its four bytes, the most significant first, as a Uint8Array }
function Host_ChecksumBytes(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
var
  Checksum: Int64;
  Bytes: TBytes;
begin
  Checksum := ArgInt(Args, Argc, 1);
  Bytes := TBytes.Create(Byte(Checksum shr 24), Byte(Checksum shr 16), Byte(Checksum shr 8), Byte(Checksum));
  Result := NewUint8Array(Bytes, Res);
end;
```

A native returns `True` with its result in `Res`, or `False` with the exception pending, which `ThrowTypeError` sets. [Write the natives](adding-built-in-types.md#write-the-natives) has the other rules, and [Arguments and bytes](adding-built-in-types.md#arguments-and-bytes) the readers used here.

**Read plain values.** `ArgInt` converts nothing: anything but a number is 0. That is enough here, because the prelude converts what a script passed before it calls the native.

**Read the bytes again after anything that can collect.** `Data` points into the heap. `ReadBytesOf` gives a new pointer after each poll. When the bytes have to outlive more than a loop, take a copy with `CopyBytesOf`.

**Poll in a loop that a script sizes.** `PollInstructionUnits` charges the work to the run's instruction limit and looks at its deadline. Without it a large buffer would outlast `--timeout`.

`NewUint8Array` is in `Goccia.TypedArrays`. Add that unit to the `uses` clause of `Goccia.HostAPI`'s implementation; the other names here are in units it already uses.

Then name the natives in `HostNatives`, in the same file. The number is the function's `length`:

```pascal
  DefineNative(RootAt(TempTop - 1), 'adler32', Host_Adler32, 2);
  DefineNative(RootAt(TempTop - 1), 'checksumBytes', Host_ChecksumBytes, 1);
```

A script never sees this object. Only the preludes get it.

## Write the Prelude

Create `source/engine/prelude/checksum.js`:

```javascript
// goccia:checksum (experimental-checksum): adler32 and adler32Bytes. Called once with the global object, the host's
// natives (n) and the preludes' shared internals; registers the module.
(function (G, n, shared) {
  'use strict';
  if (shared.config['experimental-checksum'] !== 'true') return;
  const { adler32: adler32Of, checksumBytes } = n;
  // the checksum of no bytes, which a first call goes on from
  const EMPTY_CHECKSUM = 1;

  const checksum = {
    adler32(data, previous = EMPTY_CHECKSUM) { return adler32Of(data, previous >>> 0); },
    adler32Bytes(data, previous = EMPTY_CHECKSUM) { return checksumBytes(adler32Of(data, previous >>> 0)); },
  };
  shared.hostModules['goccia:checksum'] = () => checksum;
})
```

**The exports are the object's properties.** `shared.hostModules` maps the module's name to a function, which runs on the first import and returns that object. Each property is a named export. This module has no default export.

**Convert here.** `previous >>> 0` gives the native a number from 0 to 2³² − 1, whatever the script passed. It also throws the `TypeError` for a symbol or a BigInt.

**Write exports as methods.** `adler32() { … }` in an object is not a constructor and has no `prototype`, as a built-in function should not.

**Capture before a script runs.** The prelude runs once, before any script. Whatever its functions call later has to be taken then. This one calls only `n`'s natives. One that needs `Math.floor` starts with `const MathFloor = Math.floor;`. See [Captured intrinsics](adding-built-in-types.md#captured-intrinsics).

**Build a large module on its first import.** A module that makes classes or tables puts them in `n.lazy.group(() => …)` and gets them with `n.lazy.force(group)` in the function it registers. A script that never imports it then does not pay for it. `jsonl.js` is short enough to copy from.

Not every module needs natives of its own. `goccia:jsonl` has none. Nor does every module need a file: `goccia:ast` is a few lines in `host.js`, beside the other things that file installs.

## Install the Prelude

Add the file to `GOCCIA_PRELUDES` in `source/shared/Goccia.PreludeIncludes.pas`, and raise the array's upper bound by one:

```pascal
    ('checksum.js', 'Goccia.ChecksumPrelude.inc', 'ChecksumSrc'),
```

The row names the file, the Pascal include made of it and the constant in that include. Write the include now, and again whenever the prelude changes. Every build does the same. The include is committed:

```bash
./scripts/generate-preludes.pas
```

Include it in `Goccia.HostAPI`, beside the others:

```pascal
{$I Goccia.ChecksumPrelude.inc}
```

Call it in `InstallHostGlobals`, in the same unit. The chain that starts with `CallPrelude('<goccia:timers>', …)` runs after `host.js`, which reads the host's configuration into `shared.config`. A prelude behind a switch belongs there:

```pascal
      CallPrelude('<goccia:checksum>', ChecksumSrc, pkLibrary, Base, 3, R, Err) and
```

`3` passes the three arguments `(G, n, shared)`. `pkLibrary` says that the classes the prelude makes are ordinary ones. Use `pkBuiltins` when `structuredClone` has to refuse their instances, as it refuses a built-in's ([Host prelude](adding-built-in-types.md#a-new-prelude-file)).

## Put It behind a Switch

A script gets the module with the command-line option `--experimental-checksum`, or with the same key in a `goccia.json`:

```json
{ "experimental-checksum": true }
```

The option is one object in `source/app/Goccia.CLI.Options.pas`. `ExperimentalAST` there is the model for each line:

| Place | What to add |
|-------|-------------|
| `TGocciaEngineOptions`, private | `FExperimentalChecksum: TFlagOption;` |
| `TGocciaEngineOptions`, public | `property ExperimentalChecksum: TFlagOption read FExperimentalChecksum;` |
| `Create` | `FExperimentalChecksum := TFlagOption.Create('experimental-checksum', 'Enable the experimental goccia:checksum module', 'Runtime');` |
| `Destroy` | `FExperimentalChecksum.Free;` |
| `Options` | `Trailing[Index] := FExperimentalChecksum;` and `Inc(Index);` |
| `ENGINE_FIXED_OPTION_COUNT` | one more |

`HostConfigJson` in `source/app/Goccia.CLI.FileEngine.pas` passes it on to the preludes:

```pascal
  Add(AEngineOptions.ExperimentalChecksum);
```

Build the runner, and the script from the top of this page runs:

```bash
lwpt build runner
./build/GocciaRunner checksum.js --experimental-checksum
```

GocciaRunner, its sandbox mode included, GocciaTestRunner, GocciaBenchmarkRunner and GocciaREPL now take the option and list it in `--help`. GocciaBundler, which runs no script, lists it too and ignores it. A program that [embeds the engine](embedding.md#runtime-extensions) has no options. It sets the configuration itself:

```pascal
Engine.ConfigJson := '{"experimental-checksum": "true"}';
```

Without the switch the module does not exist: the prelude returns before it registers anything, and an import fails as for any unknown name.

A module that is no longer an experiment loses its switch. Delete the lines above and the prelude's first check.

## Test It

Give each export its own file under `tests/built-ins/Goccia/checksum/`, and turn the switch on for the directory in its `goccia.json`:

```json
{ "experimental-checksum": true }
```

`tests/built-ins/Goccia/checksum/adler32.js`:

```javascript
/*---
description: adler32 computes RFC 1950's checksum of a buffer's bytes
features: [Goccia, experimental-checksum]
---*/

import { adler32 } from "goccia:checksum";

const bytes = new TextEncoder().encode("Wikipedia");

describe("adler32", () => {
  test("is the checksum of the bytes a buffer or a view shows", () => {
    expect(adler32(bytes)).toBe(300286872);
    expect(adler32(bytes.buffer)).toBe(300286872);
    expect(adler32(new DataView(bytes.buffer, 0, 4))).toBe(adler32(bytes.slice(0, 4)));
    expect(adler32(new Uint8Array(0))).toBe(1);
  });

  test("goes on from an earlier checksum", () => {
    expect(adler32(bytes.subarray(4), adler32(bytes.subarray(0, 4)))).toBe(300286872);
  });

  test("reads a buffer longer than a chunk", () => {
    const long = new Uint8Array(200000).fill(255);
    expect(adler32(long)).toBe(adler32(long.subarray(70000), adler32(long.subarray(0, 70000))));
  });

  test("refuses a value without bytes, and a checksum that is no number", () => {
    expect(() => adler32("Wikipedia")).toThrow(TypeError);
    expect(() => adler32()).toThrow(TypeError);
    expect(() => adler32(bytes, Symbol())).toThrow(TypeError);
  });
});
```

`tests/built-ins/Goccia/checksum/adler32Bytes.js`:

```javascript
/*---
description: adler32Bytes gives the checksum as four bytes, the most significant first
features: [Goccia, experimental-checksum]
---*/

import { adler32Bytes } from "goccia:checksum";

test("adler32Bytes returns the checksum's four bytes", () => {
  const result = adler32Bytes(new TextEncoder().encode("Wikipedia"));
  expect(result instanceof Uint8Array).toBe(true);
  expect([...result]).toEqual([17, 230, 3, 152]);
});
```

Build the test runner and run the directory:

```bash
lwpt build testrunner
./build/GocciaTestRunner -P tests/built-ins/Goccia/checksum
```

Natives that allocate also run with a small nursery and a verified heap, which finds a value that a collection moved:

```bash
python3 scripts/engine/gcstress-tests.py build/GocciaTestRunner 8 tests/built-ins/Goccia/checksum
```

### The Tripwire Test

A prelude that GocciaTestRunner installs has a test that it looks up nothing a script can replace. `scripts/check-test-structure.ts` fails without one. Add the switch to `tests/built-ins/prelude-intrinsics/goccia.json`, and create `checksum.js` beside it:

```javascript
/*---
description: The checksum prelude looks up nothing a script can replace
features: [Goccia, experimental-checksum]
---*/

import { adler32, adler32Bytes } from "goccia:checksum";
import { expectClean, installTripwire } from "./helpers/tripwire.js";

const wire = installTripwire();
afterAll(() => wire.uninstall());

test("goccia:checksum", () => {
  const bytes = new Uint8Array([1, 2, 3]);
  expect(expectClean(wire.watch(() => adler32(bytes)))).toBe(851975);
  expect(expectClean(wire.watch(() => adler32Bytes(bytes))).length).toBe(4);
});
```

```bash
./build/GocciaTestRunner -P tests/built-ins/prelude-intrinsics/checksum.js
bun run scripts/check-test-structure.ts
```

This test imports the module before its watch starts, so it does not see what runs during that import. A module that is built on its first import also goes into `SPECIFIERS` in `lazy-setup-host-modules.js`, which imports each one under the watch, and into `FILES` in `scripts/test-cli-apps.ts`, which checks that the watch saw the build.

## Document It

- **The exports** get a section in [Built-in Objects](built-ins.md), or a page of their own when they need more than a table, as [AST Built-ins](built-ins-ast.md) is. A new page also needs its place in the site's menu, `website/src/lib/docs-groups.ts`.
- **The module's name** goes into the list in [Runtime Extensions](embedding.md#runtime-extensions), with its `ConfigJson` key while it has a switch.
- **A decision** about the module's shape that a later change should not undo is an [architecture decision record](adr/README.md).

## Checklist

- [ ] Natives in `source/engine/Goccia.HostAPI.pas`, each with its `DefineNative` line in `HostNatives`
- [ ] `source/engine/prelude/<name>.js`, which registers `shared.hostModules['goccia:<name>']`
- [ ] Its row in `GOCCIA_PRELUDES`, with the array's upper bound raised
- [ ] The include in `source/generated`, committed
- [ ] Its `{$I …}` and its `CallPrelude` in `Goccia.HostAPI`, after `<goccia:host>` when it reads `shared.config`
- [ ] The switch: six places in `Goccia.CLI.Options`, one in `HostConfigJson`
- [ ] A test file per export and a `goccia.json` in `tests/built-ins/Goccia/<name>/`
- [ ] A tripwire test and the switch in `tests/built-ins/prelude-intrinsics/`, and a module built on its first import in the two [lists](#the-tripwire-test) of such modules
- [ ] The heap stress run, when a native allocates
- [ ] The documentation
