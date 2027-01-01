# A regular expression search scans for its next start, and a lazy loop for its exit

**Date:** 2027-01-01
**Area:** `engine`, `performance`, `limits`
**Refines:** [ADR 0317](0317-regexp-searches-look-at-the-run-limits.md)'s consequence that the skip to the next start
position reads without a look; its decisions stand.
**Related:** [ADR 0128](0128-regexp-vm-resource-limits.md),
[ADR 0325](0325-the-searches-of-one-pattern-share-a-countdown.md)
**Issue:** [#1518](https://github.com/frostney/GocciaScript/issues/1518)

## Context

A search for import lines, `/^((?:import|export)\b[^;]*?\bfrom\s*)(["'])(\.\.?\/[^"']+)\2/gm`, took 5 to 30 times as
long as in Node. Instruction counts of a production build on 2.46 million code units with 16,000 lines that start with
`import` or `export` gave the parts:

| Part | Million instructions |
| --- | --- |
| The whole `matchAll` | 676 |
| The lazy loop `[^;]*?`, one choice point per character, and the rest of the pattern | 565 |
| Going from character to character to the next line start | 69 |
| The attempts at the line starts, with the choice between the two words | 42 |
| What `replace` adds to the search | 17 to 39 |

On a large real code base, where few lines are imports, the walk to the next line start was the largest part (168 of
378). A word, `/\bWord\b/g`, cost 21 instructions per code unit before its first character was found, and its `replace`
copied the subject before it knew of a match and the whole result once more at the end.

## Decision

- **The skip to the next start position scans several code units at a time**, in plain Pascal on 64-bit words: for the
  first two characters of the text that every match starts with, for one of up to three characters, or for a line
  terminator when every path starts with `^` under `m`. A larger set is looked up unit by unit. The set of first
  characters and the text are checked before an attempt, at a line start too, where only the line start was before.
- **A lazy loop over one character instruction goes past the characters its exit cannot start with.** The analysis that
  finds loops that never give a character back (what can the paths from the loop's exit consume first) now answers for
  lazy loops too. Where the exit can begin, the loop makes its choice point as before; elsewhere the exit's attempt would
  have failed, so no result changes. A loop whose exit can match without consuming, or starts with a back reference, is
  left as it was.
- **A code unit that a loop passes that way counts one step.** Trying the exit there cost four or more per character,
  which is two code units for a surrogate pair under `u`, so no search meets the step limit that did not meet it before.
- **The long scans look at the run's limits.** The skip to a start position looks every 1,048,576 code units and brings
  the matcher's next look a step closer per 16. A lazy loop's scan ends at the matcher's next look and goes on after it.
- **`replace` reads the subject in place**, collects the replacements and makes its result once, at its length. That copy looks at
  the limits every 65,536 code units, as the one it replaces did.

## Consequences

- The counts of the same build, in million instructions: the import `matchAll` 676 to 72 on the generated text and 378 to
  48 on the real one, its `replace` with a callback 714 to 90 and 408 to 62, the word's `replace` 88 to 41 (12,000
  matches) and 137 to 25 (none). `/\{[^]*?\}/g` takes a twentieth. Patterns that
  gain nothing stay within one percent: a match of words, an identifier pattern, a split, trailing white space, and short
  texts in a loop.
- The scans are ordinary code, the same on each platform; on a 32-bit target a word takes two registers.
- A greedy loop still gives its characters back one at a time, and `split` still tries a pattern at every position.
  Neither is part of this change.
