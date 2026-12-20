# A module's names are found through tables, and the loader's searches count in the compile profile's totals

**Date:** 2026-12-19
**Area:** `engine`, `compiler`, `modules`, `profiler`
**Refines:** [ADR 0277](0277-a-runs-deadline-covers-its-compile.md)'s "each search of a module's import or export
names (`AddImport`, `AddExport`, `AddIndirect`), whose lists grow with the module": a search no longer walks the
list, and the look at each name stays for the reason given under Consequences.
**Related:** [#3001](https://github.com/frostney/GocciaScript/issues/3001), [#3016](https://github.com/frostney/GocciaScript/issues/3016), [ADR 0164](0164-compile-phase-profile.md), [ADR 0277](0277-a-runs-deadline-covers-its-compile.md), [Profiling: compile profile](../profiling.md#compile-profile---profilecompile)

## Context

A module's compile and its link looked each name up by walking a list:

- while `CollectModule` read the declarations, the import names, the export names and the exported locals, once for
  each name added;
- while a name was linked, a module's local exports and then its indirect exports (`ResolveExport`);
- while a namespace was gathered, the names collected so far, once for each name an `export *` added
  (`ExportedNames`).

Each walk is as long as its list, so a module's load grew with the square of the number of names it exports. A module
of 50,000 `export const` lines took 17.7 s to load where the same lines without `export` took 0.12 s, and a namespace
import of a JSON file of 50,000 keys took 3.0 s where importing one of its keys by name took 0.07 s
([#3001](https://github.com/frostney/GocciaScript/issues/3001)).

`--profile=compile` ([ADR 0164](0164-compile-phase-profile.md)) counted none of these walks: for 25,000 exports it
reported 51 ms of compile and no counter out of line. ADR 0164 charges every count to the function open at the time,
and the loader's walks happen while a module is linked or a namespace is first read, when no function is being parsed
or compiled.

## Decision

**Each search among a module's names goes through a table once its list has 16 names, and each search is counted:
the compiler's in the record of the function open at the time, the loader's in the totals only.**

### Two tables, by what they index

- `TNameIndex` (`Goccia.Compiler`) keeps the first index of each string of a `TStringList` that only grows at its
  end, and takes in the strings appended since its last search when it is asked. The import names, the export names
  and the exported locals are such lists: the compile searches each between two appends, the duplicate test before
  every add. `ExportedNames` uses one over the list of names it gathers.
- A module's record (`TModuleInfo`) builds one table of its local exports and one of its indirect exports at the
  first search (`FindLocalExport`, `FindIndirectExport`). The compile, the reader of a bytecode file or the loader of
  a data file has finished those arrays before anything searches them, and the tables rely on that. The table keeps
  the address and length of the array it was built from and is built again for another one: a cheap check against
  an array assigned anew or grown, not against a name written in place.

Each answers what the walk answered, the first index of the name, so the first duplicate export is the one reported
and a namespace lists the same names in the same order. Below 16 names the list is walked, the threshold
`UnicodeStringList` uses for its own table.

### The counters

`moduleNameLookups` counts the searches and `moduleNameProbes` the names each compared: the names walked below 16,
and 1 through a table, as ADR 0164 says of a counted operation that is replaced.

- The compiler's searches go to the function open at the time. Collecting a module's declarations is charged to its
  `<module>` record. Where code uses an imported name, or a name no scope declares, the search that tells whether it
  is an import is charged to the function that holds that code.
- The loader's searches belong to no function's parse or compile. They are added to the totals of the text report and
  of the JSON export and to no record, so for these two counters the totals can exceed the sum of the records.

### Rejected

- **A sorted list with a binary search.** An import's slot is its index in the list, and the first duplicate has to be
  reported in source order, so the lists keep the order of the declarations.
- **One table type for both uses.** One follows a list of strings while it grows, with a search between every two
  appends; the other reads a finished array of records. A table built anew at each append would cost what the walk
  did.
- **Charging the loader's searches to the importing module's `<module>` record.** Linking one module resolves names
  in the modules it imports from, and a namespace is gathered when it is first read, which can be at run time: the
  record would hold work that is not that module's compile.

## Consequences

- Measured on macOS arm64 with production builds, whole-process wall time: 50,000 `export const` lines load in 0.30 s
  (17.7 s before), one name imported from an export list of 50,000 names in 0.09 s (9.0 s), and a namespace import of
  a JSON, TOML or YAML file of 50,000 keys in 0.10 to 0.28 s (3.0 to 3.2 s). The rows that were linear did not move.
- The tables are ordinary heap, outside `--max-memory`, and as large as the names of the source: a module of 65,000
  exports peaks at 93.8 MB of resident memory against 90.5 MB before.
- `scripts/test-cli-profiling.ts` holds the cost without a clock: the probes of a module of n exports stay within a
  bound in proportion to n.
- The `--timeout` checks that came with [ADR 0277](0277-a-runs-deadline-covers-its-compile.md)
  ([#2965](https://github.com/frostney/GocciaScript/issues/2965): the tables in `scripts/test-cli-apps.ts` and
  `scripts/engine/limits-test.sh`) lose their cases of one statement with many module names: a file of 10,000 names
  now runs in 32 to 37 ms on a desktop Mac, the process's start included (an empty file takes 10 to 13 ms), below
  the 50 ms that is the smallest limit those checks set. The
  compile still looks at the run's limits at each name, because one statement's list of names has no cap, and no test
  times that look.
- Not covered: the modules of a program and the requests of one module are still found by walks, so a load grows with
  the square of the module count ([#3016](https://github.com/frostney/GocciaScript/issues/3016)).
