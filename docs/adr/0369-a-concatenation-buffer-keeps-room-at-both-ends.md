# A concatenation buffer keeps room at both ends, and a run of prepends writes in place

**Date:** 2026-12-26
**Area:** `strings`, `gc`, `memory`
**Related:** [ADR 0202](0202-the-memory-limit-counts-keys-and-shapes-and-refuses-sized-allocations-first.md), [#3616](https://github.com/frostney/GocciaScript/issues/3616), [#2890](https://github.com/frostney/GocciaScript/issues/2890)

## Context

A concatenation of 256 code units or more is a view of a growable buffer (`ckStrBuf`). Appending to the newest view
of a buffer wrote in place, so a loop of `s += x` was amortised linear. Nothing let a prepend do the same: `s = x + s`
copied the whole of `s` into a new buffer at every step. 40,000 four-character prepends to a string of 1,000 allocated
12.96 GB over 1,180 collections, and under `--max-memory` a loop of them that ran until the limit refused it did not
finish in two minutes at any limit from 8 to 40 MiB (#3616). A prepend buffer existed for one caller only: the names
`Function.prototype.bind` gives (`PrependChars`), with a flat backing string of its own.

A buffer's capacity was a field of the cell. A size class can make the cell larger than that capacity, and a field
for the start of the text would have made every buffer 8 bytes larger on a 64-bit target.

## Decision

- **Room at both ends.** A buffer's text is `Chars[Start .. Used - 1]`. A concatenation writes in place after a view
  that ends at `Used` when room follows, and before a view that starts at `Start` when room precedes; where both are
  possible it takes the one that copies less. Nothing in `[Start, Used)` is ever rewritten, so every older view, and
  every string another variable holds, keeps its text.
- **Where a new buffer's room goes.** The capacity is an append's: 1,024 code units for a result of 512 or fewer,
  else `ConcatBufferCap`, twice the result when that fits and else the result and a share of the room left (ADR 0202's
  reservation, made before the buffer). A concatenation that makes a new buffer is a prepend when its left operand is
  the shorter and its right one is flat or starts where its buffer's text starts, whatever the left one is, so a
  prefix built by a concatenation of its own counts. The room goes after the text, as before, unless the
  concatenation is a prepend and the buffer it copies from was itself made by one (`sbPrepended`): then half before
  the text and half after it, or all before it when prepends have written into that buffer in place
  (`sbPrependedInPlace`) and no append has (`sbAppended`, set by an append in place or by one that copied a buffered
  string into a new buffer; a new buffer carries the marks on). So the first prepend to a string copies it into a
  buffer with room at the end, the second into one with half the room at the front, later ones write in place, and
  once a run of prepends has filled that room the next buffer puts all its room at the front. A wrap of a string
  that was prefixed once copies it once, as before, and a run of wraps after a run of prepends splits the room
  between the two ends after its first wrap instead of copying at each one. A one-off `"<" + s + ">"` copies `s` once, as before; an append never makes
  room before the text, so a run of appends after a prepend grows as an append's buffer does; and the room in a buffer
  is never more than an append's buffer would hold: at most the result's length when the result is longer than 512
  code units, counted in what is reserved.
- **The capacity is the cell's.** The `Cap` field is gone: the capacity is what the cell holds (`StrBufCap`), which a
  size class can only make larger, so a buffer moved to old space may have more room after its text than was asked
  for. The field's place holds `Start`, and a buffer is no larger than before.
- **A view further in is a slice.** A view from `Chars[0]` is a buffered string (`cfBuffered`). One from further in
  is a slice of the buffer (`cfBuffered` and `cfSlice`) whose offset counts from where a flat string's characters
  start: `STRBUF_SLICE_SHIFT` (4 code units on 64-bit targets, 2 on 32-bit) fewer than its place in the buffer. It
  reads the buffer as a slice reads a flat string, so `StrChars` and the JIT's character read need no case of their
  own. `SubString` copies a substring of one, as it copies one of a buffered string, so that a short piece kept does
  not keep the buffer alive. `Start` is therefore 0 or at least `STRBUF_SLICE_SHIFT`, which a prepend or a new buffer that
  would start between them gives up.
- **The longest string.** `ConcatStrings` tests the result's length against `MAX_STRING_LENGTH` (536,870,888 code
  units) before anything else, and its callers throw `RangeError: Invalid string length` (#3569).

## Consequences

- 40,000 prepends allocate about 3 MB and no collection runs; appends, one-off concatenations and short strings take
  the paths they took before.
- `PrependChars` stays for bound names; it now tests that a slice's parent is a flat string before it reads its
  prepend-buffer mark, since a slice's parent can be a concatenation buffer.
- A string kept from the middle of a run of prepends or appends keeps the whole buffer alive, as an older view of an
  append buffer already did; a substring of it does not.
- `scripts/engine/regress/string-buffer-ends.js` checks random prepends, appends, slices and shared strings against a
  model under heap verification, in the interpreter and compiled; the CLI checks count the work of runs of prepends
  at two sizes.
