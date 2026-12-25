# A program's modules and a module's requests are found through tables, and a namespace resolves its names in one pass

**Date:** 2026-12-25
**Area:** `engine`, `compiler`, `modules`, `profiler`
**Refines:** [ADR 0279](0279-module-names-are-found-through-tables.md), whose tables of one module's names stand. Its
"Not covered" item, the modules of a program and the requests of one module, is covered here.
**Related:** [#3016](https://github.com/frostney/GocciaScript/issues/3016), [#3001](https://github.com/frostney/GocciaScript/issues/3001),
[ADR 0139](0139-a-reload-links-into-the-cached-module-record.md), [Profiling: compile profile](../profiling.md#compile-profile---profilecompile)

## Context

Loading a program walked lists that grow with it:

- `FindModule` compared a resolved address with every module record loaded so far, and `FindModuleByPath` and
  `SameFileAsHostModule` walked every record too;
- `DepOf` found the module a request names by walking the module's requests, and the compiler's `AddRequest`,
  `AddEager`, `AddDeferred` and `IsEager` walked the requests and phases collected so far before each one it added;
- the host's resolver looked up the specifier each resolved module was first imported by in a string list, by name and
  without regard to case (`IndexOfName`), once for every resolution;
- the walks of the graph kept the records they had met in lists searched from the start (`CollectGraph`,
  `ExportedNames`, `InnerModuleEvaluation`, the asynchronous ancestors and dependencies), and `ResolveExport` its
  resolveSet;
- a namespace resolved each of its names on its own, and each resolution asked every `export *` of the module;
- `ExportedNames` returned each `export *` module's names to the module that names it, as GetExportedNames does
  (16.2.1.7.2.1), so a chain of n `export *` passed each name up every level of it.

So a load grew with the square of the module count. On `main` at `3e141f8b`, a production build on Linux x86_64, a
tree of 1,000, 2,000, 4,000 and 8,000 modules, each importing two others, loaded in 0.33, 0.91, 3.7 and 13.6 s, and
`import * as ns` of a module of 2,000 `export *` declarations took 10.9 s.

## Decision

**Every search for a module record, for one of a module's requests and for a record a walk has met goes through a
table, and a namespace's names are resolved together, each module's names once.**

### The records of a program

- `RecordTable` holds the records that are not superseded under a key of what `FindModule` compares: the realm, the
  module type, whether the key is virtual, the script origin, and the path. A host file's real path is converted and
  folded as `SameText` compares it (to the system code page, ASCII letters in one case), so two spellings that differ
  only in case share a key, and the host's identity of the file (`SameHostFileIdentity`) still decides between them.
  The table holds the first of a key's records, and each record names the next one under its key (`NextByKey`), in the
  order they were made; `FindModule` applies its old test to them, so it finds the record the walk of every record
  found. Most keys have one record, so the chain costs two fields of a record and no list. The table is built again when the system code page has changed since its keys
  were folded.
- `PathTable` holds the records by the name each was loaded under, chained the same way (`NextByPath`), for `FindModuleByPath` and an `import()` made by
  eval code, and `HostRecords` the records made for the host, for `SameFileAsHostModule`.
- A record that becomes superseded (a changed file, [ADR 0139](0139-a-reload-links-into-the-cached-module-record.md), or an
  aborted run's record) leaves both tables at once (`Supersede`).

### The specifier a module was first imported by

The host keeps, for each module key, the first specifier that resolved to it, which a load error shows. The list
stays, and an index beside it holds each entry under its name lowered with `AnsiLowerCase`; a search compares only the
entries under the name's lowered form, with the `AnsiCompareText` the list compared with. On Unix both functions go
through the run-time library's one case table, so two names compare equal exactly when they lower alike, and the
search finds the entry the list's walk found. The search is counted as a module-record lookup.

### One module's requests

`TModuleInfo` keeps a table of its requests and one of the phases (eager, deferred) each request has, as it keeps its
exports' ([ADR 0279](0279-module-names-are-found-through-tables.md)): from 16 entries on, built at the first search and
kept by the compiler's appends; a bytecode file's reader assigns the arrays whole, and the first search builds the
table again. The bytecode format does not change.

### The walks of the graph

The records a walk has met are a `TRecordSet`: a list in the order they were met, searched through a table from 16
records on. `ResolveExport`'s resolveSet is searched through a table the same way. `CollectGraph` no longer searches
its list at all: a record in it is linking, which the walk tests first. The ancestors an asynchronous module's end
makes ready are sorted with a merge sort.

### A namespace

`ExportedNames` walks the `export *` graph depth first and adds each name where the walk first meets it, unless the
list holds it already or it is a "default" met through an `export *`. GetExportedNames builds each module's list and
adds to it the names it does not hold from each list below; adding the names that are not yet held gives the same
list whether it is done at each level or once, so the order and the names are those of the recursion. The module's
own names are added as they are, as before.

`GetNamespace` lists its names (`ExportedNames`) and takes each name's resolution from a table of the
module's resolutions. A module's table holds what `ResolveExport` answers for each name it exports (an ambiguous name
included): its own exports resolved by name, and for its `export *` declarations the tables of the modules they name,
merged, "default" and the module's own names left out, and a name two of them resolve differently ambiguous. Each
module reached through `export *` has its table made once; the last module to name it takes it, the others copy what
it brings.

This gives what resolving each name on its own gave. One resolution asks each (module, name) pair it reaches once: a
pair asked a second time answers null, and the first asking passes up every binding reachable from it. So a name's
answer at the start is decided by the set of bindings reachable from there, whichever path reaches them first, and a
module's answer for a name is the same wherever the resolution started. When the `export *` declarations reached form
a cycle, no tables are made and each name is resolved on its own, as before.

### The counters

The compile profile counts the searches for a module record (`moduleRecordLookups`) and the records each compared
(`moduleRecordProbes`), and the searches among one module's requests (`moduleRequestLookups`) and the requests each
compared (`moduleRequestProbes`), as ADR 0279's module-name counters count theirs: the compiler's in the record of the
function open at the time, the loader's in the totals only.

### Rejected

- **A key of the lower-cased path.** `SameText` compares the path converted to the system code page, ASCII letters
  alone in one case: a key folded any other way can split two spellings `SameText` equates, or the host's identity of
  the file would no longer be asked.
- **Each name resolved on its own, with the module a request names found through a table.** One name through n
  `export *` then costs n, and a namespace of n names n * n.
- **A list of records under each key.** Two list objects for each module, one in each table, for keys that almost
  always hold one record.
- **A table of a module's resolutions kept with its record.** A record's dependencies change when one of them is
  superseded and loaded again, and a kept table would have to follow; one made for one namespace holds no such state.

## Consequences

- Measured on Linux x86_64 (4 cores) with production builds of `main` at `3e141f8b` and of this change, whole-process
  wall time, best of two, the two builds in one run:

  | Program | `main` | This change |
  |---|---|---|
  | a tree, each module importing two others: 1,000 / 2,000 / 4,000 / 8,000 modules | 255 / 944 / 3,518 / 13,799 ms | 60 / 108 / 222 / 420 ms |
  | 2,000 imports of one name each, in one module | 909 ms | 150 ms |
  | one name through 2,000 `export *` | 990 ms | 117 ms |
  | `import * as ns` through 2,000 `export *` | 12,359 ms | 127 ms |
  | `import * as ns` through a chain of 4,000 `export *` | 9,832 ms | 214 ms |
  | `GocciaBundler` on 32,000 `import` lines | 2,510 ms | 119 ms |

  A program of one module runs as fast as on `main`: 200 runs of each build, alternating, gave medians of 8.01 and
  8.01 ms.
- The tables hold about 460 bytes for each module whose real path is 100 characters long: the record key, the
  record and path table entries, the specifier index entry, and the two chain fields of the record. That is 1.5 KiB
  for a program of one module and 3.5 MiB for 8,000, measured as heap in use by the same tables filled the same way.
  The peak memory of the tree of 8,000 modules is 57.8 MiB against 52.6 MiB on `main`; the rest of the difference is
  what the walks of the graph keep while they run. A program of one module peaks at 21.1 MiB against 20.8 MiB.
- `scripts/test-cli-profiling.ts` holds the cost without a clock: seven programs (a tree, a module of n imports, one
  name and a namespace through n `export *`, a namespace through a chain of n `export *`, n modules importing one with
  top-level await, n deferred imports) load at 1,000 and 2,000 modules, and the records, requests and names each
  compares stay within 2.5 times from the first size to the second.
- A namespace through `export *` declarations that form a cycle still resolves each name on its own.
- Windows compares the specifier list's names with the user's locale, which can call two names equal that lower
  differently (such as `ß` and `ss`); those names now keep an entry each, where the list kept the first. Only a run on
  Windows can show it.
