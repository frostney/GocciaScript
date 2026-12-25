# The host reads the data it is given with the realm's own JSON.parse and by the data's own properties

**Date:** 2026-12-25
**Area:** `engine`, `embedding`, `modules`
**Related:** [#3507](https://github.com/frostney/GocciaScript/issues/3507),
[ADR 0343](0343-a-built-in-runs-only-the-code-its-specification-names.md),
[Embedding: Injecting Custom Globals](../embedding.md#injecting-custom-globals),
[Virtual Modules](../virtual-modules.md#definition-schema)

## Context

An embedder can inject globals and define virtual modules between two runs of one engine, and so can the command
line after a `--globals` JavaScript module has run in the script's engine. Each of these reads data the host passes:
`InjectDataGlobals`, `InjectInlineGlobal`, a module manifest, a config's `modules`, `module` and `extends`, and an
inline module's JSON descriptor.

`DataValue` in `Goccia.HostAPI` parsed JSON with whatever the global object's `JSON.parse` held when it was called. A
script of an earlier run that replaced `JSON.parse` decided what the next globals and modules held, one that made
`JSON` an accessor had its getter called, and one that deleted `JSON` made `InjectDataGlobals` and the others fail
with `Cannot read globals from a .json file` and `InjectInlineGlobal` inject the text itself as a string. This is the
fault ADR 0343 records for built-ins.

The objects the data parsed to were then read with ordinary property reads. The config reader read `extends`,
`modules` and `module` with `Get`, and the virtual-module prelude read a descriptor's `type` with `Get`. A key the data
did not hold was found on `Object.prototype` when a script had put one there: a manifest module without a `type`
loaded as text after `Object.prototype.type = "text"`, and a config without `extends` read the file a script named in
`Object.prototype.extends`. The error for a descriptor whose `type` was not one GocciaScript knows converted that
value with a template literal, which called the `join` or `toString` a script had put on a prototype.

## Decision

- **JSON is parsed with the realm's own `JSON.parse`.** `DataValue` calls the engine's JSON parser (`Goccia.JSON`,
  through `JSONTextHook`, which also parses a JSON module), never the global object's `JSON` by name. The error a bad
  text gives is the same `SyntaxError` with the same message and position. The other formats' parsers are already the
  ones the preludes bound when the host was installed.
- **The host reads the data by its own properties.** The config reader takes `extends`, `modules` and `module` only
  when the config holds them as its own data properties. A virtual-module descriptor's `type` counts only when it is
  the descriptor's own property, as its `content` already must be. A descriptor with no own `type` is JavaScript.
  An unknown `type` that is a primitive is named in the error as before; one that is an object, a function or a
  symbol is not converted, and the error says the type is not a string.

Not chosen:

- **Capturing the global `JSON.parse` when the host is installed.** The engine's parser, which JSON modules use, is
  already there and needs nothing captured.
- **Creating the parsed objects without a prototype.** The data's objects reach scripts as globals and module exports,
  where they are ordinary objects, as `JSON.parse` makes them.

## Consequences

- What a script did to `JSON`, `JSON.parse` or `Object.prototype` in an earlier run changes nothing the host's later
  injections and module definitions give the next run, and runs none of the script's code.
- A JavaScript or TypeScript manifest whose descriptor inherits `type` from its prototype, rather than holding it,
  now defines a JavaScript module.
- After a script deleted `JSON`, a `.json` globals file, manifest, config or inline descriptor loads, where it failed
  with `Cannot read globals from a .json file`, and `InjectInlineGlobal('retries', '3', Err)` injects the number 3,
  where it injected the string `"3"`.
- `Virtual module "<address>" has a type that is not a string` replaces the converted text for a `type` that is an
  object, a function or a symbol.
- `scripts/engine/host-data-parse-test.pas` replaces `JSON.parse`, makes `JSON` an accessor that counts its reads,
  deletes `JSON`, and gives `Object.prototype` a `type`, `extends`, `modules` and `module`, each in a first run, and
  checks what every host path gives the second run; it also replaces `Array.prototype.join` and
  `Object.prototype.toString` and checks that a descriptor with an array or object `type` runs neither.
  `scripts/test-cli-apps.ts` checks the command line's `--globals=<module> --globals=<file> --global=<name=value>`.
