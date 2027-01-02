# An engine image's arenas lie where no sparse number points

**Date:** 2027-01-01
**Area:** `engine`, `embedding`
**Issues:** [#3747](https://github.com/frostney/GocciaScript/issues/3747), [#3748](https://github.com/frostney/GocciaScript/issues/3748)
**Related:** refines [ADR 0274](0274-engine-clone-from-a-verified-image.md)

## Context

An engine image is built three times, each time in an arena of its own, at 2^44 plus the slot times 2^35. On Linux it is
refused when a word of the program's globals changed during the builds to an address in one of them.

A word can read as such an address by chance. The RTL heap keeps masks of 32 bits in its globals, one bit for each size
of free block. After an unrelated change to the engine two of them, `$00000008` and `$00001010`, were `$101000000008`
together, an address in the third arena. That is so in every run of the same binary, so every engine of the process was
built in full instead of copied.

## Decision

The arenas start at `$1D6800000000`, 2^35 apart as before. The upper half of the first addresses has seven or eight bits
set with gaps between them, where the third arena at 2^44 had two. Two masks read as an address there only when those
very sizes have free blocks and hardly any other has. The rule that refuses an image stays as it is.

The range ends at `$256800000000`. Linux on x86-64 places a program, its libraries and its mappings above it, also when
it maps from the bottom up (from `$2AAA00000000`).

## Consequences

A word can still match by chance. The image is then refused, which costs time and gives no wrong result.

Alternatives considered:

- **Refusing only for a global that points into all three arenas.** It misses a global that the first build alone set to
  something each build has, an atom say: no other check sees it, and it is left pointing at memory that is gone.
- **Leaving the RTL heap's variables out of the comparison.** Their names and layout belong to the compiler's version.
