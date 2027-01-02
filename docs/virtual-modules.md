# Virtual Module Configuration

<!-- search: module from a string or JSON, module in memory -->
Virtual modules let a host supply ECMAScript modules without writing them to
the ambient filesystem. Use them for host-provided application dependencies;
use global injection only when application code must consume an implicit
global binding. A module that belongs to the engine itself is a
[`goccia:` module](adding-host-modules.md) instead.

Virtual modules use the ordinary module loader. Static and dynamic imports,
import attributes, Import Bytes, source and defer phases, relative imports,
`import.meta`, module caching, and the bytecode VM all follow
the same paths as filesystem modules where the module kind and enabled flags
support them.

## Executive Summary

- **Modules without files** — a host gives a script modules under addresses of its own, such as `host:settings`, from a string, JSON, text or bytes
- **Ordinary modules otherwise** — static and dynamic imports, import attributes, `import.meta` and the module cache work as they do for files
- **Three places to define them** — `--module` and `--modules` on the command line, the `module` and `modules` keys of a config file, or `TGocciaEngine` from Pascal
- **They win over files** — a virtual module takes precedence over an import map, and over a file of the same name with a warning; a clash with a host or `goccia:` module is an error
- **The run's limits hold for them** — a manifest or module that is evaluated before the entry has the run's time, instruction, memory and stack limits

## Definition Schema

A module map is an object whose keys are module addresses and whose values are
descriptors. Every descriptor has `content` and may have `type`, each as its own
property: a `type` the descriptor inherits does not count ([ADR 0352](adr/0352-the-host-reads-its-data-with-the-realm-s-own-json-parse-and-by-its-own-properties.md)):

```json
{
  "host:settings": { "type": "json", "content": { "version": 3 } },
  "host:database": { "content": "export const connect = () => 'ok';" },
  "host:asset": { "type": "bytes", "content": "AQID" }
}
```

| Type | Content |
|------|---------|
| `javascript` | ECMAScript module source; this is the default |
| `typescript` | Alias for `javascript` |
| `json` | Any JSON value |
| `text` | UTF-8 text exposed as the default export |
| `bytes` | Base64 decoded and exposed as an immutable byte array |

Descriptor structure and base64 are validated while configuration is applied.
JavaScript and TypeScript source is parsed and linked only when the module is
loaded.

## CLI and Config Files

Use `--module` for an inline definition:

```bash
./build/GocciaRunner app.mjs \
  --module='host:config=export const answer = 42;'

./build/GocciaRunner app.mjs \
  --module='host:data={"type":"json","content":{"answer":42}}'
```

On Linux and macOS the name before the first `=` is read from the argument's
bytes as UTF-8 in every locale, as a path is and as a config's `module` entry
is UTF-8 text, so `--module='./é.js=…'` defines the module an import of
`./é.js` reaches under `C` or ISO-8859-1 too. A name whose bytes are not UTF-8
fails with status 2 and the message a path argument gets. The source or
descriptor after it is text in the locale's code page, as `--global`'s value is
([ADR 0366](adr/0366-a-module-name-or-import-map-key-argument-is-utf-8-in-every-locale-and.md)).

Use repeatable `--modules` options for bulk manifests:

```bash
./build/GocciaRunner app.mjs \
  --modules=modules.json \
  --modules=generated-modules.ts
```

Bulk manifests may be JSON, JSON5, TOML, YAML, JavaScript, or TypeScript.
JavaScript and TypeScript manifests must default-export the module map. A
manifest is evaluated before its definitions are registered, so it cannot
import modules that it defines itself.

Who named the manifest decides how much it may do:

- A manifest named on the command line (`--modules`) is the user's own choice.
  It is a host file, always read from the filesystem, and it and its own
  imports are host requests the `read` capability does not check while the
  manifest is being loaded. Code it leaves behind — a global function that
  calls `import()`, say — runs later as guest code, so such an import is a
  guest read: it needs a `read` grant outside the module graph and is refused
  with `PermissionDenied` without one. Under `--deny-read` (an outright `read`
  deny) the manifest is evaluated in an isolated loader. An engine whose
  module provider does not read the host filesystem (`GocciaRunner`'s sandbox
  mode) always evaluates it in an isolated loader.
- A manifest a config file names (`"modules": "./manifest.js"`, or an array of
  paths, of any format) is the repository's choice, so it runs under the
  capability set of the script the config governs
  ([ADR 0122](adr/0122-unified-capability-model.md)). Reading it is a guest
  read, judged with the directory of the config that names it as the project:
  a manifest inside that directory is covered as the module graph is, so a
  root config's manifest also serves a subfolder with a config of its own;
  anything else needs a read grant; and a read deny refuses it with `PermissionDenied`
  and a `read.file` audit event. A JavaScript or TypeScript manifest is
  evaluated in an engine of its own with that capability set, so its imports
  are judged like the script's even while it loads, and whatever it leaves on
  its global object stays in that engine; only its default export reaches the
  script, as data.

Project config may contain a module map directly:

```json
{
  "modules": {
    "host:config": { "content": "export const answer = 42;" }
  }
}
```

The singular `module` config key accepts one inline definition or an array of
definitions. The `modules` key also accepts one manifest path or an array of
paths. Paths and relative definition addresses are resolved from the config or
manifest that declares them, including declarations inherited through
`extends`.

An empty array for `modules` or `module` clears what the configs it extends
define with that same key: their manifests are neither read nor judged against
the script's capabilities. `"modules": {}` clears nothing. The root config's
modules stay beside those of a per-file config, whose empty array clears only
the configs it extends itself.

Configuration precedence is CLI, then per-file config, then root config.
Within one level, a later definition may replace an earlier definition until
the module is first loaded.

The shared CLI hosts expose these options. In sandbox mode `GocciaRunner`
applies them after installing its runtime modules, so attempts to shadow `fs` or `goccia`
are configuration errors.

## Limits

What a file's engine parses or evaluates before its entry runs under the run's
limits, in every runner that takes it: a `--modules` manifest and a config's
`modules`, `--globals` modules and data files, `--global` values, `--module`
definitions and the `host-environment` module
([ADR 0367](adr/0367-every-step-before-the-entry-runs-under-the-runs-limits.md)).

- **`--timeout` and `--max-instructions`** count from the start of each step,
  with a deadline and a budget of their own of the run's values. The entry's
  own starts when it is handed to the engine. An embedder's shared instruction
  budget is charged for every step, as for the entry
  ([Embedding § Sharing an instruction budget](embedding.md#sharing-an-instruction-budget)).
  Installing the names of a data file or a globals module counts one
  instruction for each name and looks at the deadline, so a file of many
  names ends at either limit too. A step that finishes after its deadline
  has passed ends as a timeout.
- **`--max-memory`** is one budget for the file's engine. A step's allocations
  count against it, and what a step keeps alive, such as a global's value or a
  virtual module's source, stays counted while the entry runs. A step meets the
  limit as an entry does: a catchable `RangeError` first, the spent limit when
  the refusals go on. A refusal while the host parses a data file ends the step
  as the spent limit does, since no script can catch it.
- **`--max-stack`** counts from the step's own first frame.
- **The audit log** gets the capability decisions a step's code makes, as it
  gets the entry's.

A step that spends a limit ends the file before its entry runs, with exit
status 1. The report gives the limit's own text, followed by the file that
spent it: `Fatal error: file timed out after 300ms` and then an indented `-->`
line with the file's full path, or `--> m.js` under `--hide-paths`. In a JSON
report the error has the limit's own `type` (`TimeoutError`,
`InstructionLimitError`, `MemoryLimitError`) and that file as its `fileName`.
A `--global` or `--module` value has no file of its own: its report has no
`-->` line, and its JSON error names the entry. Under `--sandbox` the run ends
as the same limit in its code ends it, and a nested run's `failureKind` is
`timeout` or `resource-limit`; only the root's report names the file.
Each file of a run has an engine of its own, so its set-up runs again under
fresh limits.

## Requests at the Top Level

A module that the host loads before the entry (a JavaScript or TypeScript
manifest, a `--globals` module, a `host-environment` module) can await a
`fetch()` at its top level, as a module that a script imports can:

```javascript
const response = await fetch("https://cdn.example/app.js");
export default { "app:remote": { content: await response.text() } };
```

The load waits for the response under the `net` capability and
[limits](#limits) that hold for the step. A globals module or manifest that a
config file names runs without the web APIs, so it has no `fetch`.

Nothing else that comes later is waited for, such as a timer, an
`Atomics.waitAsync` wait, or a request that an earlier globals module or
[step](running-in-steps.md) made. A module still waiting when none of its
requests is left fails to load with `did not finish evaluating`, as does a
manifest that a host function loads during a run and that awaits a request
([ADR 0424](adr/0424-a-module-the-host-loads-first-waits-for-its-network-requests.md)).

## Resolution and Collisions

Configured names are canonical module addresses. Relative imports inside a
virtual JavaScript module resolve from that module's address: `./x.js` in
`mem:/a.js` is `mem:/x.js`, and in a module named `addr` it is `x.js`. When no
module has that address, the import fails with `Module not found`. It never means
a file, nor an alias or import map's entry for one. `import.meta.url` returns the
canonical address, `addr` in that module, and `import.meta.resolve()` uses the
same loader resolution seam.

A virtual module named by a host file path imports the files beside it. The
loader resolves its parent directory through aliases such as symlinks, junctions
and Windows short names. The configured filename can name a virtual module even
when no file exists. A `file:` URL as a name is an address like any other URL.
Do not start a name with `<`: the engine names code without a file that way, such
as `<eval>`, so a relative import in such a module does not resolve from its name.

Virtual definitions take precedence over import maps and filesystem modules.
When both a virtual definition and filesystem resolution match, the loader
emits a warning and uses the virtual definition. A collision with a registered
host module or `goccia:` runtime module is a configuration error.

ShadowRealm children inherit the definition set but create separate module
records, values, evaluation state, and caches.

## Embedding API

<!-- search: register or define a module from Pascal -->
`TGocciaEngine` (`Goccia.Embed`) defines virtual modules before `Run`, after
`PrepareHost`; each call returns False with the reason in `Err`:

```pascal
var
  Err: UnicodeString;
begin
  { one definition: "address=source", or address= followed by a JSON descriptor }
  if not Engine.DefineInlineVirtualModule(
    'host:database=export const connect = () => "connected";', '', Err) then
    WriteLn(Err);
  { a module map in JSON, JSON5, TOML or YAML }
  if not Engine.DefineManifestVirtualModules('modules.json', Err) then
    WriteLn(Err);
end;
```

`DefineConfigVirtualModules` reads a config file's `modules` and `module`
keys, and `DefineModuleManifestVirtualModules` takes the module map from a
JavaScript or TypeScript module's default export. Relative addresses and paths
resolve from the declaring file's directory, or from the `Base` argument of
`DefineInlineVirtualModule`.

See [ADR 0094](adr/0094-virtual-modules-use-the-module-loader.md) for the
architectural decision that keeps virtual modules inside the ordinary loader.
