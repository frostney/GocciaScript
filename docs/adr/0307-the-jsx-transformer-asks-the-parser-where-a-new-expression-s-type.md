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
`new Box<number>/5` divides, and `new Box < (f()) > /<b>/.test(s)` compares. The parser decides it with two readers,
one for lists that read as types whole and one that turns a list away for what no type holds.

The transformer had its own, shorter version of those rules (#3226). It answered "comparison" wherever it was unsure:
at a template with a substitution, at any `new` and at a mapped type's `as`. So valid divisions after such lists were
refused (#3258). The parser has the last word on the same text, so wherever the two disagree a valid file fails.

## Decision

**The transformer asks the parser.** For the `<` after `new` and its callee in a TypeScript file it creates a lexer
and a parser on its own input and calls `TGocciaParser.NewTypeArgumentsEnd` with the offset. That restarts the lexer
there and runs the probe that the parse itself runs. The lexer reads on demand, so a list costs its own tokens and the
one after it. A `<` that compares costs the tokens up to where the parser turns it away. The transformer's own rules
for such a list are gone.

**The callee is followed as it is copied.** The transformer notes a name, an expression in brackets and their members
after `new`, and asks at the `<` that comes next. What is in the brackets is read as any other source, so a regular
expression, an element or another `new` in them needs no rule of its own.

**One parser serves the whole file,** the expression containers in attributes included. The parser remembers by source
offset which `<` opens no list, so a chain such as `new a < (new a < (new a < (b)))` is not read again from each `<`.

**A type holds no element.** Within a type after `as` or `satisfies` and within a list the parser read, a `<` never
opens an element. An element always holds a `/`, and no type does outside a string, a template or a comment. In a
TypeScript file the same goes for a `<` right after `new`, which opens a constructor type's type parameters.
TypeScript refuses an element there too. In a JavaScript file one stays an element.

Extending the transformer's own rules was the alternative. It would have needed a second copy of the parser's reader
for whole types, which has to change whenever the parser's does.

## Consequences

- The two agree by construction. When the parser reads a list more precisely, as #2680 asks, the transformer follows.
- `Goccia.JSX.Transformer` depends on `Goccia.Parser`. The parser does not depend on the transformer.
- A `.tsx` file that has a `<` after `new` and its callee, with an element in it or not, has what follows lexed twice,
  and its line starts indexed once more. Other files pay nothing.
- The parser reads the text of an element in a comparison as code, up to the first `/` in it. The lexer it uses here
  puts no source in its errors, because a copy of the source for each quote in such text would make the pass
  quadratic. Text with `//` or `/*` in it still reads as a comment, so the parser goes on past it: many comparisons
  such as `new a < (<i>http://x</i>)`, more than one to a line, take time that grows with the square of their number.
- The type after `as` or `satisfies` is still found by the transformer's own walk. It has no comparison to be confused
  with: a `<` after a type name on the same line there always opens a list. It takes no brackets that hold a bare `/`
  for a type, so an element in the parameters of a method named `as` stays one.
- A class expression is followed as a callee only in parentheses: after `new class {}<T>` a `/` still starts a regular
  expression.
