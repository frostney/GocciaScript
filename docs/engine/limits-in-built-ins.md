# Limits inside built-ins

## Executive Summary

- **Why this page** — a run's [execution limits](README.md#execution-limits) are checked at jumps and calls; native code that runs for long has neither, so it looks at them itself
- **A look** — `PollInterrupt`, `PollDeadlineLimits` or, below the engine, `CheckNativeWork` sees the deadline, a host's abort and, where it charges, the instruction limit
- **How often** — from every element of a loop to every 65,536 steps of the RegExp matcher and every 1,048,576 code units of a scan; each section has its figures
- **Before you write a native loop** — bound what it does between two looks by a count or a length that the script cannot raise

## Loops over elements

A built-in whose loop runs as often as the script says (an array-like's `length` up to 2^53 - 1, a `split`, an
iterator's values, an object's own keys) polls the run's `Interrupt` each step (`PollInterrupt`), since it takes no back
edge or call and may allocate nothing the memory limit counts: `Array.prototype.join.call({ length: 2 ** 53 - 1 })` ends
at the deadline instead of running on. Listing own keys (`Object.keys`, `Reflect.ownKeys`) polls once per key, and so
does each built-in that then walks them (`Object.values`, `entries`, `assign`, `getOwnPropertyDescriptors`,
`defineProperties`, `freeze`, `isFrozen`, spread, rest, `for-in`): a String object's millions of characters are millions
of keys, whose index atoms count against the memory limit for as long as the engine lives. A spread array looks once per
1,024 values, for one unit each.

## Parsers of JSON, YAML and TOML

`JSON.parse`, and with it a JSON module import, charges one step per value it reads, as `JSON.stringify` charges one per
element or member it writes. It polls every 1,024 values, behind a countdown, and charges the rest when the text is
read. A long span polls on its own: a string's value (however the string is written), a run of white space and a
number's digits each charge one step per 4,096 code units. Before it reads, it copies the whole text in pieces of 65,536
code units, with a look at the limits between them that charges nothing. A parse under way when the deadline passes, the
budget is spent or the host aborts ends at its next poll with the limit's error and frees what it built.

The YAML and TOML parsers behind `goccia:yaml`, `goccia:toml` and their file imports charge one step per YAML event,
and one per TOML table header, key-value line, array, inline table and entry of either (`CheckDataWork`, through
`CheckNativeWork`). A span of 4,096 code units or more charges one more step for each 4,096 it reads: a YAML scalar or
other token, with the blank lines and comments before it; a TOML string, bare key, bare value, or run of white space,
blank and comment lines, each counted on its own; and each pass over the digits of a long number. Nothing else is
charged, so a document without such a span counts the steps it counted before.

Other passes look at the limits without a charge (`CheckDataLimits`, through `CheckNativeLimits`): the scan for control
characters that each parser makes before it starts, every 4,096 code units; the YAML scanner, every 1,024 tokens, so
that tokens that make no event, such as document markers, stop too; the walks over a mapping's keys and the keys a YAML
merge copies, every 1,024, and the walks that build a YAML key's canonical text, at each container and every 1,024 items
or 4,096 code units of a string; the parts of a dotted TOML key, every 1,024 parts and every 4,096 code units of them;
and the conversion of the parsed tree into the JSON text the engine builds its values from (`DataTreeToJSON`), every
1,024 nodes and every 4,096 code units of a string. Each parse first copies its text in pieces of 65,536 code units with
such a look between them, as `JSON.parse` does. So an import of a 20 MB file that holds one YAML scalar stops within
about 15 ms of a deadline that passes while it reads, on an arm64 Mac; it used to read the whole scalar first, more than
a second past the deadline. A plain scalar is then compared with `null`, `true` and `false` only when it is as long as
the word.

What still runs without a look at the limits is outside the parsers' loops. A garbage collection does not stop for a
deadline: one on a heap of millions of parsed values takes tens of milliseconds (about 55 ms for the 2,000,000 objects
of a JSON array of 48 million characters on an arm64 Mac). Freeing what a stopped parse built takes 7 to 11 ms for
20,000 TOML tables, and giving back the copy of a text of 100 million code units about 6 ms on Linux x86-64. An import
reads and decodes its file before its parse starts.

## Regular expressions

A regular expression search looks at the deadline and the host's abort while it runs ([ADR
0317](../adr/0317-regexp-searches-look-at-the-run-limits.md)). The matcher looks every 65,536 of its steps, on one
countdown: across all the start positions a search tries, the lookarounds it runs, a lookaround inside a lookaround too,
and the pattern's next searches ([ADR 0325](../adr/0325-the-searches-of-one-pattern-share-a-countdown.md)). So the short
searches of a loop over matches look as often as one long search. A back reference counts toward it three steps per code
unit it compares, and each write of all the capture slots (two per group) a step per four slots: an attempt's clearing,
a choice point's save and restore, a lookaround's copy in and out. So a pattern of thousands of groups looks as often as
one of a few. `/(?:a|x)*b/.test(("a".repeat(20000) + "c").repeat(40))`, which ran 18 s under `--timeout=100`, ends
within a few milliseconds of it. The step limit is apart and unchanged: it counts per start position.

The matcher works out from a pattern what it can go past without trying, and reads that four code units at a time: a
search the positions that cannot start a match (under `m`, `^` goes from line to line), and a loop over one character
the characters that what follows it cannot start with, a lazy `[^;]*?` forward and a greedy `.*` on its way back from
the end of its run ([ADR 0447](../adr/0447-a-regular-expression-search-scans-for-its-next-start-and-a-lazy-loop-for.md),
[ADR 0448](../adr/0448-a-greedy-loop-goes-back-to-where-what-follows-it-can-start.md)). What a loop passes that way
counts one step of the matcher per 16 code units. Each time such a greedy loop goes back counts one more, and so does
each place where the text that has to follow is compared and does not stand, with one per four code units of it that do.
The skip to the next start position and the way back of a greedy loop look at the limits every 1,048,576 code units, and
a lazy loop's scan at the matcher's next look. The scan over a greedy loop's run has no look.

### Loops over the matches

The native loops over a search's matches look at all the limits every 1,024 matches, behind a countdown. These are
`match` with a global pattern, `replace` and `replaceAll` with a pattern or a string, and `split` with a pattern, which
searches for each separator where no script code can tell that from the specification's try at every position. A `split`
pushes all of a pattern's groups for each part, so it looks sooner by one search per 8 groups. The searches between two
looks of the loop share the matcher's countdown, so together they take at most 65,536 steps without a look. Each match,
or each part a `split` makes, costs one step of an instruction limit, as each part of a `split` with a string does; a
`replace` of one match costs its one step. The matcher's own steps cost nothing: a search is one call, as an `indexOf`
is. So a single long search under `--max-instructions` alone runs to its end, and a deadline or the host's abort stops
it. The loop that builds a replacement looks sooner the longer its template is. A replacer function is script code
called for each match, and `matchAll` hands out one match each time script code asks for the next: both stop as script
code does. A `Symbol` method called directly and a subclass's `exec` run through the prelude's JavaScript, which does
too.

## Long strings

A built-in that reads a whole string looks at the deadline and a host's abort every 4,096 to 65,536 code units
(`PollDeadlineLimits` in `Goccia.VM`): `normalize`, the case mappings, `encodeURIComponent` and its siblings,
`parseInt`, `parseFloat`, `Number`, `JSON.stringify` and the comparison of two long strings, also in a search through
an array. So does the hash of a long string that becomes a key of an object, a `Map` or a `Set`, or a `Symbol`'s.
`TextEncoder` looks every 262,144, `BigInt` every `LOOK_WORK` steps, a RegExp compile every `REGEXP_STEP_WORK`. None
charges instruction units. `escape` and `unescape` are prelude JavaScript and stop as script code does. `normalize`
hands the normalizer pieces across whose ends nothing reorders or composes, so the result is the whole text's.

`repeat`, `padStart` and `padEnd` write a long text in pieces of at most 65,536 code units, and look at the limits after
each full one, for one step of an instruction limit (`RepeatCodeUnits`). A text of 500 million code units is 1 GB of
fresh memory, and on a busy or virtual machine the system can take long to hand it out ([ADR
0324](../adr/0324-the-deadlines-timer-thread-is-joined.md)).

Strings that `join`, `JSON.stringify`, `padStart`, `padEnd`, `repeat` and a concatenation (`+`, `+=`, `concat`,
template literals) build stop at V8's length bound, 536,870,888 code units, with `RangeError: Invalid string length`,
before anything is made. A longer source does not compile (`Source is too long`): the passes over it count in 32 bits.

## BigInt

BigInt multiplication, division, exponentiation, radix conversion and parsing take time that grows faster than
their operands, so `TBigInteger` asks the engine through `BigIntegerAbortCheck` as it goes: a spent limit stops the
operation, and its caller polls and aborts before the unfinished value is used. A BigInt has at most 2^30 bits (V8's
bound), but a literal is not checked. `BigInt` refuses a longer string as no number (`SyntaxError`); a product, power
or left shift past it is `RangeError: Maximum BigInt size exceeded`, decided from the operands' sizes. A shift count of
any size is exact: a right shift past the bound leaves 0 or -1. A power of two raised to a power is a shift.

## Code below the engine

Code below the engine, in `source/units`, cannot call `PollInterrupt`: a sandbox's glob, grep and fuzzy search walk
files and run the regex matcher of `Goccia.RegExp.VM`. It polls `CheckNativeWork` (`Goccia.NativeLimits`) instead,
which charges one unit of native work through the `NativeWorkHook` the engine installs for as long as the thread has
a VM (`PollInstructionUnits`): it observes the same deadline, instruction budget, memory refusal and host abort as
`PollInterrupt`. A refusal raises `ENativeWorkStopped` with the engine's error pending, the uncatchable abort of a
spent limit or the catchable `RangeError` of a memory refusal, and the native returns `False` with it pending. On a
thread with no engine there is no run, and `CheckNativeWork` checks nothing
([ADR 0207](../adr/0207-a-runs-limits-live-in-the-engine.md)). `scripts/engine/native-work-hook-test.pas` checks this.
Code below the engine that waits for another thread, such as a provider download waiting for its worker, waits
through `WaitForNativeEvent` (`Goccia.NativeLimits`) and the `NativeWaitHook` the engine installs beside
`NativeWorkHook`: the wait is the engine's `WaitForRunEvent`, so a host's abort wakes it, and it returns `False` once
the host has aborted the run. It reads the run's deadline from the deadline it was given
([ADR 0211](../adr/0211-a-provider-download-runs-on-a-worker-the-run-stops-waiting-for.md)).
