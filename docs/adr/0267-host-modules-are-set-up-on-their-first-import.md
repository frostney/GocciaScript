# Host modules are set up on their first import

**Date:** 2026-12-09
**Area:** `engine`, `runtime`
**Related:** refines [ADR 0266](0266-temporal-and-intl-are-set-up-on-their-first-use.md),
[Adding built-in types — Captured intrinsics](../adding-built-in-types.md#captured-intrinsics)

## Context

Once Temporal and Intl wait for their first use ([ADR 0266](0266-temporal-and-intl-are-set-up-on-their-first-use.md)),
the host's preludes are the largest part of an engine's set-up for a script that prints one line:
`InstallHostGlobals` runs them all before the first run. Six of them only back modules and data file imports that most
scripts never use:

- `json5.js`: `goccia:json5`, and `.json5` and `.jsonc` files;
- `jsonl.js`: `goccia:jsonl` and `.jsonl` files;
- `delimited.js`: `goccia:csv` and `goccia:tsv`, and `.csv` and `.tsv` files;
- `datatree.js`: `goccia:yaml` and `goccia:toml`, and `.yaml`, `.yml` and `.toml` files;
- `semver.js`: `goccia:semver`;
- `asynchooks.js`: `node:async_hooks`.

Nothing they define is reachable before one of those modules or files is imported, or before the host reads a
globals, module-manifest or virtual-module config file in JSON5, TOML or YAML, which it parses with that module's
`parse`. Each registers a function under the module's specifier in `shared.hostModules` and under each file extension
in `shared.dataFormats`, and the module loader (and, for those host files, `DataParser` in `Goccia.HostAPI`) calls
it.

## Decision

- **Each of the six is split as ADR 0266 splits a prelude.** Its capture prologue still runs in `InstallHostGlobals`.
  The rest is a group's build (`n.lazy.group`), which returns what the module functions and the formats need and
  reads only the prologue's captures. A build must not read anything a script can change, so the values the install
  used to read live are captured in the prologue (`Object.keys`, `Object.defineProperty`, `Symbol.toStringTag`,
  `Boolean.prototype.valueOf`). For the same reason a build uses index loops instead of `for...of`, and
  `CreateDataPropertyOrThrow` instead of an assignment that a setter on `Object.prototype` would see.
- **No placeholders.** The module functions and the format functions call `n.lazy.force(group)`. The first call runs
  the build through `RunSetup`, uncharged and outside the run's limits, and every call returns the build's result. A
  module object is what it was: `goccia:jsonl`, `goccia:csv`, `goccia:tsv`, `goccia:yaml`, `goccia:toml` and
  `goccia:semver` return the same object on every import, `goccia:json5` and `node:async_hooks` a new object over the
  same functions.
- **Eager mode.** When deferred set-up is off (`GOCCIA_LAZY_SETUP=0`, `SetLazySetup(False)`), `InstallHostGlobals`
  runs every build its preludes declared before it returns, and one that throws fails that install, as ADR 0266's
  builds do at an install. A build that throws at a first import is an engine fault, as in ADR 0266.
- **The other host preludes stay eager in this step.** `console.js`, `modules.js`, `host.js` and `timers.js` make the
  host itself. The web platform's preludes (`url.js`, `web.js`, `events.js`, `fetch.js`) define globals and read each
  other's at install and at call time, so deferring them needs placeholders and captures shared between groups. That
  is a later change.

## Consequences

- An engine whose script imports none of the six modules or data formats, and whose host reads no JSON5, TOML or YAML
  globals, manifest or config file, does not build them. On darwin-arm64,
  preparing the host fell from about 1.32 ms to 1.04 ms per engine (medians of runs of 100 engines in one process).
- What a script sees is unchanged. `tests/built-ins/prelude-intrinsics/lazy-setup-host-modules.js` imports each module
  for the first time under the tripwire and expects no lookup, and `lazy-setup-host-data.js` does the same with a
  `.json5`, `.jsonl`, `.csv` and `.toml` file, whose format builds its module; a `scripts/test-cli-apps.ts` section
  requires the first import of each group's module or data file to allocate more there than with `GOCCIA_LAZY_SETUP=0`
  or heap snapshots, which run the builds first, so a watch that came after the build fails it. Another makes the first
  imports in a nested `runScript` child, isolated and shared, under the parent's deadline, and requires the eager
  engine's output and least instruction limit. `scripts/engine/lazy-setup-test.pas` gains four probes (42 first uses in
  all, where ADR 0266 lists 38): it imports them, makes their first use throw, and imports them after a script replaced
  `Object.keys`, `Object.defineProperty` and `Boolean.prototype.valueOf` and put a setter on `Object.prototype`, and
  imports them after a script gave `Object.prototype` a recording accessor for every name the six preludes spell, so a
  build that reads a name an object lacks prints it. Each probe runs with and without deferred set-up and must print the
  same output and count the same instructions.
- Accounting changes slightly, the same way with and without deferred set-up. Building is not charged, as the install
  was not. The module functions and data formats now call `n.lazy.force`, so each module's first `import` counts 2 to 4
  more instructions (`goccia:json5` and `node:async_hooks` 4, `goccia:csv`, `goccia:tsv`, `goccia:yaml` and
  `goccia:toml` 3, `goccia:jsonl` and `goccia:semver` 2). The parsers and serializers now sit one closure deeper, so
  using them counts a little less: parsing and serializing a small JSON5 document 155 fewer, a small JSONL, CSV, TSV,
  YAML or TOML parse 2 to 39 fewer, a `semver` or `AsyncLocalStorage` call 1 or 2 fewer; importing a small `.csv` file
  counts 2 more, and a small `.tsv`, `.toml`, `.yaml`, `.jsonl`, `.jsonc` or `.json5` file 2, 7, 21, 40, 83 or 85 fewer
  (least instruction limits against the commit before this change). The memory a module's functions take is allocated at
  its first import instead of in `InstallHostGlobals`, with the consequences ADR 0266 lists.
