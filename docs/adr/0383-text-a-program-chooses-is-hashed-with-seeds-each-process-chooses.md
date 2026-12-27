# Text a program chooses is hashed with seeds each process chooses

**Date:** 2026-12-27
**Area:** `engine`, `modules`, `bytecode`
**Related:** [#3661](https://github.com/frostney/GocciaScript/issues/3661),
[ADR 0019](0019-custom-hash-maps-over-tdictionary.md),
[Core patterns § Hashing text a program chooses](../core-patterns.md#hashing-text-a-program-chooses)

## Context

Nearly every table of names hashed them with a fixed function; only the bytecode record check seeded its hash for
the process. `TOrderedStringMap` used DJB2, and the engine's string hash, which the atom table, shapes, dictionary
objects and `Map` and `Set` keys index by, used FNV-1a from a fixed offset basis. A program or a `.gbc` file could choose names that all fall into one probe run, and loading n of them then
took time in n squared: a module exporting 32,768 names built from blocks of `"Ab"` and `"BA"`, which share a DJB2
hash, took 27.6 seconds to import where ordinary names take 0.3. FNV-1a's bit k depends only on bits 0 to k of the
code units it takes in, and its step carries a difference only upward. So names built from blocks of `"AB"` and of
U+8041 U+8042 share its low 16 bits and fall together in the atom table, and names built from blocks of `"A"` and of
U+00C1, whose units differ only in bit 7, take two values of its low 8 bits from any offset basis: each U+00C1 in
place of an `"A"` flips bit 7 of those bits and leaves the rest. Seeding the linker's maps alone would have left compiling quadratic: the bundler took
7.4 seconds to compile the same module.

## Decision

- **One hash for text a program or a file chooses.** `Goccia.StringHash` is FNV-1a over the UTF-16 code units (or
  bytes), started from its offset basis xored with a seed the process chooses when it starts. A code unit above
  U+00FF has its high byte multiplied by a second, odd seed and folded into its low bits first (`StringHashUnit`), so
  that a high byte reaches the low bits with the seed's bits. Text with no unit above U+00FF is hashed in one pass that
  gathers its units' bits; other text takes a second pass with the fold, so the hash costs Latin-1 text what it did
  before.
- **The high half is added to the low half at the end** (`StringHashFinish`). Names whose units differ in pairs by
  0x80 then spread over a table's low bits too: 1,024 names of blocks of `"A"` and U+00C1 took at least 979 of the
  65,536 values of the low 16 bits under each of 8,000 seeds tried, where FNV-1a alone gives them at most 512.
- **No stronger mixer.** Names that differ only in their last characters, such as `key0`, `key1` and so on, land a
  fixed number of slots apart, as they did under the fixed FNV-1a, and the addition keeps that. With MurmurHash3's
  finalizer after the loop, which this change first used, 200,000 `Map.get` calls in key order took 30 per cent
  longer and 400,000 `Map.set` calls with object stores 11 per cent longer, at the same instruction count: the
  finalizer scattered the keys over the table.
- **Every user takes it.** `TOrderedStringMap`, `HashChars` in `Goccia.Core`, the scanner's and the lexer's
  identifier tables, the compiler's name tables and the bytecode record check, and each `TDictionary` keyed by such
  text through `TSeededUnicodeStringComparer` or `TSeededRawByteStringComparer`. `TDictionary`'s own hash stays where
  the engine or the host picks every key (the heap snapshot's name index, the host's module factories and
  providers), in the package manager, and in the test runner's snapshot tables, whose keys are reported in the
  dictionary's order.
- **Nothing depends on where a key lands.** No hash is stored beyond the process, a table is walked in its own order
  and never in hash order, and a profile counter counts one probe for each lookup through a hashed table.

## Consequences

- Names built to collide under a fixed hash load in linear time, from source and from `.gbc`. The check in
  `scripts/test-cli-profiling.ts` times an import of eight times the names against eight smaller imports.
- Program output, `.gbc` bytes and profiles taken with `--profile-deterministic` are the same from run to run.
- It is not a cryptographic hash: a process that could watch the hashes could learn the seeds, and no table shows
  them. Nor does it rule out every family of names that shares low bits under all seeds; it spreads the families
  above, and the unit tests of `Goccia.StringHash` and `TOrderedStringMap` check them.
- The hash loop takes seven instructions for each code unit of Latin-1 text, where the fixed FNV-1a took eight.
  Loading, compiling and starting take within about one per cent of the instructions they took before; the numbers
  are in the pull request of #3661.
