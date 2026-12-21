/*---
description: Under ASI a type-only export goes on across line breaks as a value export does
features: [compat-asi, types-as-comments]
---*/

// `export` is only valid at module scope, so the forms are declared here
// rather than inside their tests. No module named here exists: a type-only
// export is erased whole, so nothing tries to load one.
type Shape = { sides: number }

export type
{ Shape }

const afterListOnNextLine = 1

export type
* from "./helpers/nonexistent-shapes.js"

const afterWildcardOnNextLine = 2

export type
* as Shapes from "./helpers/nonexistent-shapes.js"

const afterNamedWildcardOnNextLine = 3

export type
{ Circle } from "./helpers/nonexistent-shapes.js"

const afterReExportedListOnNextLine = 4

export type { Square }
from "./helpers/nonexistent-shapes.js"

const afterListBeforeFrom = 5

export type *
from "./helpers/nonexistent-shapes.js"

const afterWildcardBeforeFrom = 6

export type *
as Polygons from "./helpers/nonexistent-shapes.js"

const afterWildcardBeforeAs = 7

export type * as
Solids from "./helpers/nonexistent-shapes.js"

const afterWildcardBeforeItsName = 8

export type * as Curves
from "./helpers/nonexistent-shapes.js"

const afterNamedWildcardBeforeFrom = 9

export
type
{
Triangle
as
Outline
,
}
from
"./helpers/nonexistent-shapes.js"
;

const afterListWithEachTokenOnItsOwnLine = 10

export
type
*
as
Planes
from
"./helpers/nonexistent-shapes.js"
;

const afterWildcardWithEachTokenOnItsOwnLine = 11

export type /* a comment that
holds a line break */ { Shape as AfterComment }

const afterCommentWithLineBreak = 12

export type // a comment to the end of the line
{ Shape as AfterLineComment }

const afterLineComment = 13

export type


{ Shape as AfterBlankLines }

const afterBlankLines = 14

export type * from "./helpers/nonexistent-shapes.js" assert
{ "resolution-mode": "import" }

const afterAssertBeforeItsBraces = 15

const first = 1
export { first }
export type
{ Shape as Between }
export const second = 2

describe("a type-only export across line breaks under ASI", () => {
  test("a specifier list may start on the line after export type", () => {
    expect(afterListOnNextLine).toBe(1)
  })

  test("a wildcard may start on the line after export type", () => {
    expect(afterWildcardOnNextLine).toBe(2)
  })

  test("a named wildcard may start on the line after export type", () => {
    expect(afterNamedWildcardOnNextLine).toBe(3)
  })

  test("a specifier list and its from clause may start on the line after export type", () => {
    expect(afterReExportedListOnNextLine).toBe(4)
  })

  test("a from clause may start on the line after a specifier list", () => {
    expect(afterListBeforeFrom).toBe(5)
  })

  test("a from clause may start on the line after a wildcard", () => {
    expect(afterWildcardBeforeFrom).toBe(6)
  })

  test("as may start on the line after a wildcard", () => {
    expect(afterWildcardBeforeAs).toBe(7)
  })

  test("a wildcard's name may be on the line after as", () => {
    expect(afterWildcardBeforeItsName).toBe(8)
  })

  test("a from clause may start on the line after a wildcard's name", () => {
    expect(afterNamedWildcardBeforeFrom).toBe(9)
  })

  test("each token of a specifier list export may be on a line of its own", () => {
    expect(afterListWithEachTokenOnItsOwnLine).toBe(10)
  })

  test("each token of a wildcard export may be on a line of its own", () => {
    expect(afterWildcardWithEachTokenOnItsOwnLine).toBe(11)
  })

  test("a comment that holds a line break may come between export type and its list", () => {
    expect(afterCommentWithLineBreak).toBe(12)
  })

  test("a comment may end the line of export type before its list", () => {
    expect(afterLineComment).toBe(13)
  })

  test("blank lines may come between export type and its list", () => {
    expect(afterBlankLines).toBe(14)
  })

  test("the braces of an assert clause may start on the line after assert", () => {
    expect(afterAssertBeforeItsBraces).toBe(15)
  })

  test("a specifier list on the line after export type ends before the next export", () => {
    expect(first + second).toBe(3)
  })
})
