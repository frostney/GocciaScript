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
or a spread; a child's are left out, as before. One parser serves every container in the file that holds no element,
as in ADR 0307.

**The text is read as every kind of function reads it.** The transformer does not know whether a container stands in
an async function, a generator, both or neither, and `await` and `yield` are operators in some and names in others. A
text that holds one of the words is read twice, as a name and as an operator; one that holds both, four times. A text
that no reading holds whole is refused where the first reading goes wrong. Otherwise a reading that is not whole is
refused when it ends at a `)`, `]` or `}` before the text's own `}`, which could close what the transformer writes
around it, or when it reads other tokens than a whole reading before it stops, as a `/` after either word does, which
divides after a name and starts a regular expression after an operator (`{await /a/.test(s)}`, `{await ++ / 1}`).
Any other reading reads the same tokens as a whole one up to where it stops, so the program's own parse fails there
where that kind applies (`{yield 1}` outside a generator), and nothing runs outside the call. The check's lexer reads
HTML-like comments, and a text with one is refused, since `--compat-annex-b` reads it to the end of its line, past the
`}`. The check's parser takes the program's automatic semicolon insertion, which changes where a statement in a
function's body ends, and every other compatibility option, which only adds syntax.

**A comma expression is one value.** As TypeScript reads it, `{a, b}` holds one expression in every place, and it goes
into the call in parentheses, `(a, b)`, as a comparison already did. A container that TypeScript reads as one
expression keeps running; text that leaves its argument some other way, such as an unbalanced `)`, is refused. Empty
braces in an attribute's value, which TypeScript's parser takes and its checker refuses, are refused, as by Babel and
Bun.

**A nested element stands in for itself.** An element inside a container was checked when it was read. For the
container's own check, its text is copied with each such element replaced by a call, `_()`, and read by a parser of its
own, so the text a check reads is about as long as the container's own text, however deep containers nest. The
stand-in for an element that spans lines holds a line break between its parentheses, so what follows it is on its last
line, as an `as` after it is. A position in that copy is mapped back to the file.

**A pragma's value is a name.** The value of a `@jsxFactory` or `@jsxFragment` pragma is copied into every call too, so
one that is not a name or names joined by dots is ignored and the default name stays, as TypeScript and esbuild ignore
such a value in their `@jsx` pragma.

The alternative was to wrap every container in parentheses and check that its brackets balance. It would refuse less
and still report a stray `)`, but it is a second set of rules for what the parser reads, and its errors would stand at
a bracket instead of at the token that does not belong.

## Consequences

- No text in braces can end the call it is copied into; the parser decides what a container holds, so the two agree
  by construction. The exception is syntax the program's parser skips rather than reads: under
  `--warning-unsupported-features` a skipped `var` statement can still split a regular expression that holds braces,
  as it does outside JSX ([#3630](https://github.com/frostney/GocciaScript/issues/3630)).
- `{await /a/.test(s)}` in an async function is refused, though it is valid there; parentheses settle it. An HTML-like
  comment in braces is refused in every file.
- A spread attribute with a comma expression, `{...a, b}`, which Babel, esbuild and Bun refuse, runs and spreads `b`,
  as in TypeScript.
- Every container is lexed and parsed once more, and twice or four times more when it holds `await` or `yield`. A
  whole `GocciaRunner` run of a 1 MB file that is nearly all elements with containers, best of five on a Linux
  sandbox, took 37% longer (622 to 852 ms); with elements nested 30 deep, 43% longer (951 to 1,357 ms); with `await`
  in three containers of each element, in an async function, 34% longer (581 to 779 ms). A nested element's text is
  read in its own containers and stands in as `_()` in those around it, so the cost grows with the size of the text,
  not with the square of its depth.
- An element misread from TypeScript syntax, such as type parameters the transformer still takes for a tag, can fail
  at a container inside it instead of at its missing closing tag.
