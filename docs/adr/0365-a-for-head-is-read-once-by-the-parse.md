# A for head is read once, by the parse, and the token after its first part says which loop it is

**Date:** 2026-12-26
**Area:** `parser`
**Refines:** [ADR 0358](0358-warning-mode-reads-a-loop-head-as-the-loop-reads-it.md). Its decision that warning mode reads
a head as the loop options read it, and skips the loop once the head is read, stands, and now holds without the step it
left out. This ADR replaces how the parser tells which loop a head is: by the parse, no longer by a search for the
head's own `;` before the parse.
**Related:** [#3091](https://github.com/frostney/GocciaScript/issues/3091),
[#3084](https://github.com/frostney/GocciaScript/issues/3084),
[#3085](https://github.com/frostney/GocciaScript/issues/3085),
[#3595](https://github.com/frostney/GocciaScript/issues/3595),
[#3087](https://github.com/frostney/GocciaScript/issues/3087),
[#3067](https://github.com/frostney/GocciaScript/issues/3067),
[Traditional `for(init; test; update)` Loop](../language.md#traditional-forinit-test-update-loop)

## Context

A `for` loop has four kinds of head (ES2026 §14.7.4, §14.7.5). A `for(;;)` head has two `;` of its own and a `for...in`,
`for...of` or `for await...of` head has none, so the parser looked for a `;` at the head's own depth before it parsed
the head, and chose the loop from what it found. That search read tokens without a parse, so it could not know the
lexical goal of a `/`: it chose a division or a regular expression by the token before it, which is a guess after `)`,
`}`, `>`, `await` and some names. A wrong guess hid the head's `;` inside what it took for a regular expression, or found
one there (#3084), or paired a bracket inside a regular expression with the head's `)` and read on to the end of the
source, once for each loop (#3085). The search also stopped being sure of a head once it met a `/`, so it left such a
head, and one whose brackets did not pair up or with a token that did not scan, to the `for(;;)` reading, which reported
a malformed `for...of` head as that loop, and warning recovery skipped it (#3091). Each loop around a head searched it
again, so a nest of loops in heads took time that grew with the square of its size (#3595). Warning mode left out the
search past a `/` for heads that start with no declaration, so it read those heads unlike the loop options (ADR 0358).

## Decision

- **The parse reads the head once, each token under the goal its place gives it.** A head that starts with a
  declaration has its first binding read; one that starts with no declaration has its target read, a
  LeftHandSideExpression. The token after that part says which loop the head is: `of` or `in` makes it a `for...of` or
  `for...in` head; any other token makes it a `for(;;)` head, and the parse goes on from that token with the rest of the
  declaration, or with the rest of the expression whose first operand is the target already read, as ECMA-262's cover
  grammars do. The `;` after it settles that it is that loop. A head whose first token begins no target (a prefix
  operator, `#x in`, an `await` operator, a generator's `yield`) is read as a `for(;;)` head's expression straight away.
  No `/` is read by a guess, and in a valid head only the start of a `using` or `await using` declaration is read twice:
  when neither `of` nor `in` follows the name, the two or three tokens up to it are read again as a `for(;;)` head's
  declaration or, in `for (using as T of xs)`, as the target.
- **A loop whose kind is off is known as soon as its kind is**: at `of` or `in`, or at the `;` that ends a `for(;;)`
  head's init. Without warning recovery it is that kind's `SyntaxError` at `for` there, as before; with it, the loop is
  skipped once its head is read whole, as ADR 0358 decides, now with nothing left out. Without either, a head whose
  first token is a prefix operator or `#` is still read as a target, so `for (++i; i < n; i++)` stays
  `Expected expression` at the `++`, and so is a head that starts with `using of =`, which stays `Expected expression`
  at its `=` (#3532). A head that starts with an `await` or `yield` operator is still read as a `for(;;)` head, and is
  that loop's `SyntaxError`.
- **A `for await` head takes a `for...of` head only** (ES2026 §14.7.5), and it is never read as a `for(;;)` head. One
  without a `;` of its own is a malformed `for...of` head, refused as the next point says. One with a `;` is refused
  where its `of` would go, after its first part or, when the head starts with a token that begins no target, at that
  token (`for await (await 1; ;)`): `Expected "of" after the left-hand side of a for await loop`, where
  `Expected '(' after 'for'` was reported at `await` from a reading of the head as a `for(;;)` head.
- **A malformed head is reported as the loop it was meant to be.** Where the `for(;;)` reading fails, the parse does
  not know which loop the head was meant to be, so the tokens from the point where a `for...in` or `for...of` head
  would have needed its `of` or `in` are searched for a `;` of the head's own. With one, the head is a malformed
  `for(;;)` head: that reading's error, or that loop's `SyntaxError` at `for` while it is off and warning recovery is
  not on. Without one it is a malformed `for...in` or `for...of` head, refused at that point in every profile:
  `Expected "of" or "in" after the left-hand side of a for loop`, or `Expected variable name` where a declaration's
  binding goes. Warning recovery does not skip it. An `of` after an operand at the head's depth ends the search, since
  no expression has one there. A bracket that is not closed leaves no `;` at the head's depth after it. A token that
  does not scan ends the search with none, and where the parse meets that token before any token that fits no head,
  the lexer's error is reported as itself, or, in a head read as a `for(;;)` head, that loop's `SyntaxError` at `for`
  while it is off and warning recovery is not on, as before. A search that reaches the nesting limit leaves the head
  to the `for(;;)` reading's error. The search still tells a division from a regular expression by the token before
  the `/`, but it runs only on a head that is a `SyntaxError` either way, past the token where the parse failed, where
  no goal is right, and it only picks which of two errors is reported.
- **A declaration named `let` in a `for(;;)` head is that loop's error in every profile.** `for (let let = 0; ; )` is
  `Expected variable name in for-init` at its second `let` with the loop's option on or off, and warning recovery does
  not skip it, as the same name written `l\u0065t` is refused at the name (#3087).
- **A name that a declaration in a head may not bind is reported at the name, in any of its declarators**, whether the
  loop's option is on or off: `l\u0065t` in strict code, and a strict mode reserved word written with an escape such as
  `st\u0061tic`. It is no error of the head's grammar, so the malformed-head rule above does not turn it into the loop's
  `SyntaxError`. `yield` used as a name in strict code is still found by the compiler, so a loop that is not compiled
  does not report it (ADR 0358).

The alternative was to keep the search and make it better: remember its result for each head, so that a loop around a
head does not search it again, and stop it at the head's end. That settles the cost of #3595, but not #3084 and #3091,
whose heads the search reads wrongly because it guesses a `/`, and a better guess is still a guess. The parse knows the
goal of every token it reads, so only reading the head with the parse settles all four.

## Consequences

- `for (x in await /a;b/.exec(s))` and the same iterable in a `for...of` head run with every loop option on, in a
  module.
- `for (a b in c / d)`, `for (let i = n / 2 of xs)`, ``for (a b in `${c / d}`)``, `for (let x = 1 of /a;b/)`,
  `for (const -1 of [1, 2)` and `for (a b # of [])` are each refused at the first token that fits no head, in every
  profile, and `for await (x / y)` at the `/`.
- Parsing a head costs the same whatever its loops hold: #3085's loops and #3595's nests parse in time that grows with
  their size, with every loop option, under warning recovery and in the default profile, where each loop of the nest
  is reported as off without a search. An error of a head's grammar, `==` among them, deep in a nest of heads is still
  searched for its `;` by each head around it, so it is reported in time that grows with the square of the nest's
  depth, as it was before (#3642), and so is a loop that is off deep in a nest of `var x = init in obj` heads of
  ES2026 B.3.5 in non-strict code, each of which is searched for its `in` to report that loop at its own `for`.
- A head that is a `SyntaxError` is still searched once for its `;`, so which error it gets can depend on a guessed `/`
  past the point where it went wrong. Whether a head is accepted never does.
- A `for...in` head while `--compat-for-in-loop` is off and warning recovery is not on is still not read past its `in`:
  it is that loop's `SyntaxError`, malformed or not, since its kind is known there.
- A head without a `;` of its own whose first token is an `await` or `yield` operator directly before `of` or `in`,
  `for (yield of xs)` in a generator, is that loop's head with a target it cannot have: `Unexpected reserved word` at
  that token, as the compiler reported it where the name was read as the target, and in module code
  `Module code must not use await as an identifier`. The tokens after the word are stepped over to find that `of` or
  `in`, not read again, so that a nest of such heads is not read once for every head around it. Warning recovery no
  longer skips it, since the parse finds it malformed; ADR 0358's skip of an error the compiler finds still holds where
  the name is one, `for (var yield of [])`.
- A loop that is off, met while the head is read, such as a `for...in` loop in an arrow function in a `for(;;)` head
  while that loop is off, is its own error, or the `for(;;)` loop's while that loop is off, without a search for the
  head's `;`: it is no malformed head, so `for (x = () => { for (;;) {} } of xs)` with no options is the `for(;;)`
  loop's `SyntaxError` at its first `for`, where it was `Expected "of" or "in"` at its `=` before. Any other feature
  that is off, such as `==`, is an error of the head's grammar, and the head is searched for its `;` past it.
