# The JSX transformer has the parser read each expression container as one expression

**Date:** 2026-12-26
**Area:** `source pipeline`, `parser`
**Related:** [#3603](https://github.com/frostney/GocciaScript/issues/3603),
[ADR 0307](0307-the-jsx-transformer-asks-the-parser-where-a-new-expression-s-type.md),
[Language — JSX](../language.md#jsx)

## Context

The JSX transformer rewrites an element into a call of the factory before the parser sees the file. It copies the
text of each pair of braces into that call: an attribute's value becomes a property's value, a spread attribute an
argument of `Object.assign`, a child or a spread child an argument. It found the closing brace by reading strings,
templates, comments, regular expressions and nested elements, and copied what was between without reading it as code.
So text that closes the argument it lands in and opens another ran outside the element: `<p>{1), (f()), (2}</p>` called
`f`, and `<p a={1, b: (f())} />` added a property `b` (#3603). The parser then read valid code and had no way to know.

The JSX grammar puts one AssignmentExpression in each of these braces, after a `...` in a spread. TypeScript 5.9.3's
parser takes a comma expression in all four places. Babel refuses it in an attribute's value, a spread attribute and a
child, esbuild and Bun in a spread attribute; all four take one in a spread child.

## Decision

**The parser reads each container.** When the transformer reaches a container's `}`, it calls
`TGocciaParser.ReadsOneExpression` on the container's text: the lexer restarts there, the parser reads one Expression
in an arena of its own, and the method says whether the next token is the end of the text and whether the expression
is a comma expression. Text that is not one expression is a `SyntaxError` at the first token that does not belong,
with the parser's message and the name of the braces it is in. Empty braces are a `SyntaxError` for an attribute's value
or a spread; a child's are left out, as before. One parser serves the whole file, as in ADR 0307.

**A comma expression is one value.** As TypeScript reads it, `{a, b}` holds one expression in every place, and it goes
into the call in parentheses, `(a, b)`, as a comparison already did. A container that TypeScript reads as one
expression keeps running; text that leaves its argument some other way, such as an unbalanced `)`, is refused. Empty
braces in an attribute's value, which TypeScript's parser takes and its checker refuses, are refused, as by Babel and
Bun.

**A nested element stands in for itself.** An element inside a container was checked when it was read. For the
container's own check, its text is copied with each such element replaced by a call, `_()`, and read by a parser of its
own, so the text a check reads is never longer than the container's own however deep containers nest. A position in
that copy is mapped back to the file.

The alternative was to wrap every container in parentheses and check that its brackets balance. It would refuse less
and still report a stray `)`, but it is a second set of rules for what the parser reads, and its errors would stand at
a bracket instead of at the token that does not belong.

## Consequences

- No text in braces can end the call it is copied into; the parser decides what a container holds, so the two agree
  by construction.
- A spread attribute with a comma expression, `{...a, b}`, which Babel, esbuild and Bun refuse, runs and spreads `b`,
  as in TypeScript.
- Every container is lexed and parsed one more time. A file of 1 MB that is nearly all containers took 27% longer to
  run (transform, parse and compile), at 4 MB the same share, and the same with elements nested 30 or 120 deep, so
  the cost grows with the size of the text, not with the square of its depth. On the website's own `.tsx` sources the
  transform alone took about a third longer.
- An element misread from TypeScript syntax, such as type parameters the transformer still takes for a tag, can fail
  at a container inside it instead of at its missing closing tag.
