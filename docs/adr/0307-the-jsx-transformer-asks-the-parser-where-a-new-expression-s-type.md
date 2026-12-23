# The JSX transformer asks the parser where a new expression's type arguments end

**Date:** 2026-12-23
**Area:** `source pipeline`, `parser`, `types as comments`
**Related:** [#3258](https://github.com/frostney/GocciaScript/issues/3258),
[#3226](https://github.com/frostney/GocciaScript/issues/3226),
[#2680](https://github.com/frostney/GocciaScript/issues/2680),
[Type annotations](../type-annotations.md)

## Context

The JSX transformer rewrites a file's text before the parser sees it, and reads that text by character. It has to know
whether a `/` divides or starts a regular expression, because an element may follow a division and a regular
expression may hold a `<b>`. After `new Box<…>` in a TypeScript file that depends on what is between the angles:
`new Box<number>/5` divides, and `new Box < (f()) > /<b>/.test(s)` compares. The parser decides it with two readers, one
for lists that read as types whole and one that turns a list away for what no type holds.

The transformer had its own, shorter version of those rules (#3226). It answered "comparison" wherever it was unsure:
at a template with a substitution, at any `new` and at a mapped type's `as`. So valid divisions after such lists were
refused (#3258). The parser has the last word on the same text, so wherever the two disagree a valid file fails.

## Decision

**The transformer asks the parser.** For the `<` after `new` and its callee in a TypeScript file it creates a lexer and a
parser on its own input and calls `TGocciaParser.NewTypeArgumentsEnd` with the offset. That restarts the lexer there
and runs the probe that the parse itself runs. The lexer reads on demand, so only the list and the token after it are
lexed. The transformer's own rules for such a list are gone.

**One parser serves the whole file,** the expression containers in attributes included. The parser remembers by source
offset which `<` opens no list, so a chain such as `new a < (new a < (new a < (b)))` is not read again from each `<`.

**A type holds no element.** Within a list or an asserted type that was read this way, and right after a `new`, a `<` never
opens an element. An element always holds a `/`, and no type does outside a string, a template or a comment.

Extending the transformer's own rules was the alternative. It would have needed a second copy of the parser's reader for
whole types, which has to change whenever the parser's does.

## Consequences

- The two agree by construction. When the parser reads a list more precisely, as #2680 asks, the transformer follows.
- `Goccia.JSX.Transformer` depends on `Goccia.Parser`. The parser does not depend on the transformer.
- A TypeScript file with JSX that writes type arguments after `new` has those lexed twice, and its lines indexed once
  more. Files without them pay nothing.
- The type after `as` or `satisfies` is still found by the transformer's own walk. It has no comparison to be confused
  with: a `<` after a type name there always opens a list.
- A callee in brackets that hold a `/` is not looked past, since that `/` may start a regular expression that holds a
  bracket.
