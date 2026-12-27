# Text a program chooses is hashed with seeds each process chooses

**Date:** 2026-12-27
**Area:** `engine`, `modules`, `bytecode`
**Related:** [#3661](https://github.com/frostney/GocciaScript/issues/3661),
[ADR 0019](0019-custom-hash-maps-over-tdictionary.md),
[Core patterns § Hashing text a program chooses](../core-patterns.md#hashing-text-a-program-chooses)

## Context

Every table of names hashed them with a fixed function. `TOrderedStringMap` used DJB2, and the engine's string hash,
which the atom table, shapes, dictionary objects and `Map` and `Set` keys index by, used FNV-1a from a fixed offset
basis. A program or a `.gbc` file could choose names that all fall into one probe run, and loading n of them then
took time in n squared: a module exporting 32,768 names built from blocks of `"Ab"` and `"BA"`, which share a DJB2
hash, took 27.6 seconds to import where ordinary names take 0.3. FNV-1a's bit k depends only on bits 0 to k of the
code units it takes in, so names built from blocks of `"AB"` and of U+8041 U+8042 share its low 16 bits and fall
together in the atom table. Seeding the linker's maps alone would have left compiling quadratic: the bundler took
7.4 seconds to compile the same module.

## Decision

- **One hash for text a program or a file chooses.** `Goccia.StringHash` is FNV-1a over the UTF-16 code units (or
  bytes), started from its offset basis xored with a seed the process chooses when it starts. A code unit above
  U+00FF has its high byte multiplied by a second, odd seed and folded into its low bits first (`StringHashUnit`).
  Two high bytes' products then differ first at a bit below 8, with the seed's bits above it, so no text can keep a
  difference out of the low bits a table indexes by. Text with no unit above U+00FF is hashed in one pass that gathers
  its units' bits; other text takes a second pass with the fold, so the hash costs Latin-1 text what it did before.
- **No finishing mixer.** Names that differ only in their last characters, such as `key0`, `key1` and so on, stay near
  each other in a table, as they did under the fixed FNV-1a. With MurmurHash3's finalizer after the loop, which this
  change first used, 200,000 `Map.get` calls in key order took 30 per cent longer and 400,000 `Map.set` calls with
  object stores 11 per cent longer, at the same instruction count: the finalizer scattered the keys over the table.
- **Every user takes it.** `TOrderedStringMap`, `HashChars` in `Goccia.Core`, the scanner's and the lexer's
  identifier tables, the compiler's name tables and the bytecode record check, and each `TDictionary` keyed by such
  text through `TSeededUnicodeStringComparer` or `TSeededRawByteStringComparer`. The package manager's tables and the
  test runner's snapshot tables keep `TDictionary`'s own hash; the snapshot tables report keys in the dictionary's
  order.
- **Nothing depends on where a key lands.** No hash is stored beyond the process, a table is walked in its own order
  and never in hash order, and a profile counter counts one probe for each lookup through a hashed table.

## Consequences

- Names built to collide under a fixed hash load in linear time, from source and from `.gbc`. The check in
  `scripts/test-cli-profiling.ts` times an import of eight times the names against eight smaller imports.
- Program output, `.gbc` bytes and profiles taken with `--profile-deterministic` are the same from run to run.
- It is not a cryptographic hash: a process that could watch the hashes could learn the seeds, and no table shows
  them.
- The hash loop takes seven instructions for each code unit of Latin-1 text, where the fixed FNV-1a took eight.
  Loading, compiling and starting take within about one per cent of the instructions they took before; the numbers
  are in the pull request of #3661.
