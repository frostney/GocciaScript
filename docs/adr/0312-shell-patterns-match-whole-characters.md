# The sandbox shell's patterns match whole characters and keep the syntax of a RegExp without u

**Date:** 2026-12-23
**Area:** `engine`, `regexp`, `sandbox`
**Related:** [#3268](https://github.com/frostney/GocciaScript/issues/3268),
[#3246](https://github.com/frostney/GocciaScript/issues/3246),
[ADR 0157](0157-sandbox-search-is-native-and-pinned-by-shared-vectors.md)

## Context

The sandbox shell compiles a `grep` or `sed` pattern as a JavaScript RegExp without flags, or with `i`
(`TSandboxSearchRegex` in `Goccia.Sandbox.Search`). Without the `u` flag the RegExp reads its pattern and its
subject as UTF-16 code units, so a character outside the Basic Multilingual Plane is two characters: `.` and
`[😀]` take half of `😀`, `😀{2}` repeats only its second half, and `^.$` does not match it. Since
[#3246](https://github.com/frostney/GocciaScript/issues/3246) the shell's commands that take one character, such as
`sed`'s delimiters, `cut -d` and `wc -m`, take it whole; `cut -c`, `tr` and `printf`'s field width and precision still
counted code units. This change brings `cut -c` and `tr` along with the patterns; `printf` stays as it is.

Three ways give a pattern whole characters:

- **The `u` flag.** It also changes what a pattern means and accepts: it refuses Annex B forms that patterns use
  today (`\-` outside a class, `\a`, a lone `{` or `]`, `\8`, a quantified lookahead), and it folds case as Unicode
  does, so with `i` the long s `ſ` matches `s`, the Kelvin sign matches `k`, and both become word characters for
  `\b`. Rewriting the escapes before compiling cannot undo the folding.
- **Translating the pattern** before it is compiled: `.` into a choice between a surrogate pair and one code unit,
  each class and `\W`, `\S` and `\D` likewise, a pair before a quantifier into a group, and a guard so that no match
  starts inside a pair. That is a second parser of the RegExp grammar beside the engine's, and an error message
  would then speak of the translated pattern.
- **A mode of the engine's own matcher.** The VM already reads its subject by code points when a program says so
  (`TRegExpProgram.FullUnicode`), and the compiler builds classes over every code point. Only the `u` flag turns
  that on today, together with its syntax and its folding.

## Decision

`CompileRegExp` takes `AMatchCodePoints` (`Goccia.RegExp.Compiler`). A program compiled with it and without `u` or
`v` reads code points as a `u` program does, and keeps everything else of a RegExp without `u`:

- The pattern's syntax, the patterns it refuses and their error messages are those without `u`.
- A surrogate pair in the pattern, written as text or as two `\uXXXX` escapes, is one character: a quantifier and a
  class range take it whole.
- The VM steps over a pair of the subject as one character, so `.`, a class, a negated class and `\W` take it
  whole, and a back reference compares code points. An unpaired surrogate is one character that never matches
  half of a pair; a back reference inside a lookbehind never starts inside a pair.
- Case folding is the one without `u`: `i` folds as the non-Unicode `Canonicalize` does, applied to whole code
  points, and `\b` and `\B` under `i` keep the ASCII word characters.
- Match positions stay UTF-16 code units.

The shell compiles its patterns with it. `-F` text without a surrogate keeps its code unit search, which cannot
split a pair; `-F` text with one is compiled as an escaped pattern in this mode. Scripts never reach the mode: the
RegExp constructor and the `fs` search functions compile as before.

## Consequences

- A pattern and a subject without surrogates compile and match exactly as before: only a subject or pattern that
  holds a surrogate can see a difference.
- With `i`, a character outside the BMP that the non-Unicode uppercase table maps, such as Deseret `𐐨` and `𐐀`,
  now matches its other case, as GNU `grep -i` does; before, its halves never folded.
- A program in this mode decodes pairs as a `u` program does. Over a 6 MB file read six times, `grep` and `sed`
  took the same time and peak memory as before, within the run-to-run noise, both on text without surrogates and on
  text full of pairs.
- `goccia:search`'s `grep` and `fs.globSync` keep working on code units, as
  [Sandbox Search Built-ins](../built-ins-sandbox-search.md) specifies.
