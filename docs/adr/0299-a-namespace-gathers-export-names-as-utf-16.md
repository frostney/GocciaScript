# A module namespace gathers its export names as UTF-16, and answers for the empty name apart from its table

**Date:** 2026-12-22
**Area:** `engine`, `modules`, `profiler`
**Refines:** [ADR 0279](0279-module-names-are-found-through-tables.md)'s "`ExportedNames` uses one [`TNameIndex`]
over the list of names it gathers": the namespace's names are gathered in a `TUnicodeStringList` instead, and its rule
(a table from 16 names, each search counted) holds.
**Related:** [#3012](https://github.com/frostney/GocciaScript/issues/3012), [ADR 0279](0279-module-names-are-found-through-tables.md), [Language: Modules](../language.md#modules)

## Context

A JSON, JSON5 or YAML module exports each top-level key under its own name, and such a key may be any string, a lone
surrogate included: `{"\ud800": 1, "\ud801": 2, "a": 4}` is valid JSON. Source text cannot name such an export (a string
export name must be well-formed Unicode, ES2026 §16.2.1.1), so a namespace is the only way to reach it.

`GetNamespace` and `ExportedNames` gathered a module's export names in a `TStringList`, whose strings are bytes, and
found the names an `export *` adds through a `TNameIndex` over that list (ADR 0279). A lone surrogate cannot be
written as bytes and came back as U+FFFD: `import * as ns from "./one.json"` listed neither key, and beside a
`"\ufffd"` key the namespace listed U+FFFD once more for each lone-surrogate key, each reading the U+FFFD key's value
([#3012](https://github.com/frostney/GocciaScript/issues/3012)). The module records, the loaders, the resolution of a
name and the namespace's keys already hold UTF-16; only this list did not.

## Decision

**A namespace's export names stay UTF-16 from the module record to the namespace's key: `ExportedNames` gathers them
in a `TUnicodeStringList` and finds the names an `export *` adds with its `FindString`, and it answers for the empty
name itself, so every search still costs what ADR 0279 counts.**

- `FindString` tests through a count of each string from `TUnicodeStringList.HASH_INDEX_MIN_COUNT` (16) strings on,
  the threshold ADR 0279 gives, and walks the list below it. It answers whether a name is present, which is all
  `ExportedNames` asks; `TNameIndex` answered the first index, which it did not use.
- The count never holds the empty string (a `TList`'s `Count` can grow by empty strings without a notification), so
  `FindString` walks the list for `""` at any length. `ExportedNames` notes whether it has added `""` and, from the
  same threshold on, answers a search for `""` from that with one probe. `moduleNameLookups` and `moduleNameProbes` are
  then what they were with `TNameIndex` for every module whose names are well-formed.
- `TNameIndex` stays for the compiler's lists, which hold names written in source and so never a lone surrogate.

### Rejected

- **Keeping `TNameIndex` and carrying the names as UTF-8.** UTF-8 cannot hold a lone surrogate either; WTF-8 could,
  but would be a second encoding of names beside the UTF-16 every other step uses.
- **Counting the empty string in `TUnicodeStringList`.** It would need every way the list's length changes to notify,
  which `TList` does not, and it would change a shared unit's behaviour for every other user to serve one caller.

## Consequences

- A data module's namespace, and a host's JSON module's, lists each key once under its own code units and reads its
  value, through `import * as`, `import()`, `import defer`, `export *` and `export * as`.
- A module whose names are well-formed costs the same lookups and probes as before. A module that now lists
  lone-surrogate names costs more, because names that were lost are now found and resolved.
- `scripts/test-cli-profiling.ts` holds the empty name to the cost of any other name.
- `UnicodeStringList`'s threshold is public, so a caller that relies on when its table starts names it rather than
  copying the number.
