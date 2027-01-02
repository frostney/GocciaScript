# A greedy loop goes back to where what follows it can start

**Date:** 2027-01-01
**Area:** `engine`, `performance`
**Refines:** [ADR 0447](0447-a-regular-expression-search-scans-for-its-next-start-and-a-lazy-loop-for.md): what a
lazy loop's scan counts toward the step limit, and its last consequence, for greedy loops. The rest stands.
**Related:** [ADR 0128](0128-regexp-vm-resource-limits.md)
**Issues:** [#4106](https://github.com/frostney/GocciaScript/issues/4106),
[#4122](https://github.com/frostney/GocciaScript/issues/4122)

## Context

A greedy loop over one kind of character, such as `.*` or `[^)]*`, takes its run in one step and keeps one frame for all
shorter counts. When the rest of the pattern failed, the matcher went back one character, restored the captures and
tried the rest again, for every character of the run. `/^.*options.*$/gm` and `/\([^)]*options/g`, common searches of
source text, took 7 to 8 times as long as in Node.

The analysis of ADR 0447 already knows what the paths from a loop's exit can start with. It used that for loops that
never give a character back and for lazy loops.

## Decision

- **A run gives back to the next character that what follows the loop can start with.** The matcher reads the run
  backward for the characters that the exit can start with, and where every path through the exit starts with one text,
  for that text. An attempt at any other character would have failed, so no result changes. The first position tried is
  found the same way, so the matcher no longer tries the rest where the run ended unless it can start there.
- **The run itself is read by a scan**, for these loops only: up to three rejected characters are compared four code
  units at a time, others are looked up.
- **It applies where it can gain:** the exit has to consume a character first, and the loop has to take some character
  that the exit cannot start with. `[a-z]*[a-z]x` and a loop before `$` go back as before.
- **The frame says which kind it is.** It names the loop's split above the pattern's code length, so a frame of another
  loop costs one comparison more.
- **Limits.** What a loop passes in a scan, forward or back, lazy or greedy, counts one step per 16 code units. A lazy
  loop's scan counted one per code unit (ADR 0447), and a greedy run three per character, as single steps do. A scan
  costs far less, so `/^(?:(?:a.*?c)?a)*$/` on 10,000 characters stopped at the step limit after 5 ms, where ordinary
  steps take about 65 ms to reach it. The scan back looks at the deadline and the host's abort every 1,048,576 code
  units, and a lazy loop's scan at the matcher's next look, which is now at most as far. The scan over a greedy run has
  no look, as the loop it replaces had none. Each time a greedy loop goes back counts at least one step, so that many
  short loops in a row, none with a place left to go back to, look at the limits too. Where the text that the exit
  starts with is compared and does not stand, that counts one step: such comparisons are work, and with a long text the
  limit would otherwise come only after seconds.
- **No search takes more steps than before.** Going back to a character was one of the three steps that taking it
  counted, whatever came of it. A character that such a loop takes one at a time therefore counts two, and each
  character that it goes back over at most one, however long the text compared there is. The text's length cannot count:
  an assertion before it can fail first, and a character whose rest was already tried costs nothing more.

## Consequences

- On 7 million code units of this repository's TypeScript, `/^.*options.*$/gm` went from 97 to 16 ms (Node 24.22: 12)
  and `/\([^)]*options/g` from 41 to 9 ms (Node: 6).
- `/^(?:(?:a.*?c)?a)*$/` on 10,000 characters returns after 11 ms (Node: 20). The work still grows with the square of
  the text there, so the step limit ends it from about 17,800 characters on, and that of
  `/^(?:(?:a.*c)?a)*$/`, which reads its run twice, from about 12,600.
- In instructions against the build before: `^.*options.*$` 0.16, `\([^)]*options` 0.19, `\w*\d` 0.36, `".*"` 0.45,
  `^.*\b(\w+)$` 0.86. Patterns that gain nothing cost at most 1.6% more: `\w+`, an identifier, `[ \t]+$`,
  `[a-z]*[a-z]x`.
- The analysis keeps two entries of about 340 bytes for such a loop. They count toward `--max-memory`, like a lazy
  loop's.
- A loop that gives back one character at a time is left where the exit can match nothing, starts with a back reference,
  or can start with everything the loop takes.
