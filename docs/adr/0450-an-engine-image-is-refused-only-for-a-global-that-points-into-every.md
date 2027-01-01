# An engine image is refused only for a global that points into every build's memory

**Date:** 2027-01-01
**Area:** `engine`, `embedding`
**Issues:** [#3747](https://github.com/frostney/GocciaScript/issues/3747), [#3748](https://github.com/frostney/GocciaScript/issues/3748)
**Related:** refines [ADR 0274](0274-engine-clone-from-a-verified-image.md)

## Context

On Linux an engine image was refused when any word of the program's globals had changed, during its three builds, to an
address inside one of their arenas. A word can read as such an address by chance: the RTL heap keeps a map of its free
blocks in a global, and after an unrelated change to the engine one of its words was `$101000000008`, inside the first
arena. That happens in every run of the same binary, so every engine of the process was built in full instead of copied.

## Decision

The globals are compared after each build with that build's own arena, and only a word that points into all three
refuses the image. Each build writes a global that holds its memory, so such a global is seen three times. A number
that means something else would have to follow the three arenas, which are 32 GiB apart.

## Consequences

A global that a single build leaves pointing at memory of its own is refused by the checks of ADR 0274 that were there
before: that build's blocks differ from the others', or a block outlives its teardown.

Alternative considered: leaving the RTL heap's variables out of the comparison. Their names and layout belong to the
compiler's version, and another unit's counters can read as an address just as well.
