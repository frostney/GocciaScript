# The docs search answers from an index on the server

**Date:** 2026-12-24
**Area:** `website`
**Related:** [The docs search](../../website/README.md#the-docs-search)

## Context

The docs have about 380 pages, 3 MB of text, and more than 300 of them are
design decisions. Their readers look for a word, an option or an error. Without
a search they had to guess the page from its title. A search had to come without
an outside service, and without making a page heavier for people who do not use
it.

Three tools were tried, two of them in two ways, in December 2026 with 47 queries a reader could type. For
each query, the page or section that answers it was written down first.

| | Loaded by the reader | Right first | Right in the first three |
| --- | --- | --- | --- |
| Fumadocs, static index | 4.6 MB | 10 | 12 |
| Fumadocs, route handler | the answer | 10 | 12 |
| Pagefind 1.6.0 | 80 to 200 KB for a first search | 20 | 26 |
| MiniSearch in the browser | 0.4 to 1.5 MB | 34 | 38 |
| MiniSearch on the server | about 3 KB for each answer | 42 | 45 |

The sizes are as Brotli sends them. The last row has the order below, which was
set with the same queries, so new queries will do somewhat worse. Fumadocs and
Pagefind were used as they come.

## Decision

- **The build writes the index** from the Markdown of the docs, one entry for
  each heading. A route handler reads it once and answers from memory.
- **MiniSearch** does the matching: words, half a last word, and small spelling
  mistakes.
- **The order is ours.** It knows what `docs-groups.ts` knows: who a page is for,
  and the name and line the menu gives it. A page for users counts most, and a
  decision record least.
- **The dialog is loaded when a reader opens it.** A page has only the button.

## Consequences

- The search needs the site's server. A copy of the pages as plain files would
  have none.
- The index, 6 MB, is part of one function. A cold one reads it in about 0.1
  seconds on a laptop, which the dialog hides by asking for nothing when it opens. The CDN
  keeps the answers until the next deployment.
- A change of the order can help one query and hurt another. A test holds what
  has to be among the first three for more than 30 of them.
