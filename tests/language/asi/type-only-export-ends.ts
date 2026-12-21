/*---
description: Under ASI a type-only export ends at a line break before a token that cannot continue it
features: [compat-asi, types-as-comments]
---*/

// `export` is only valid at module scope, so the forms are declared here
// rather than inside their tests. No module named here exists: a type-only
// export is erased whole, so nothing tries to load one.
type Shape = { sides: number }

let calls = 0
const call = () => { calls++ }

export type { Shape }
(call)()

const callsAfterList = calls

export type * from "./helpers/nonexistent-shapes.js"
(call)()

const callsAfterWildcard = calls

export type { Circle } from "./helpers/nonexistent-shapes.js"
/shape/.test("shape") && call()

const callsAfterReExportedList = calls

export type { Shape as AfterComment } /* a comment that
holds a line break */ call()

const callsAfterCommentWithLineBreak = calls

// `assert` begins an assert clause only on the line of the module path. On
// the next line it is an identifier, read here through a getter on the
// global object, and the braces after it are a block.
let assertReads = 0
Object.defineProperty(globalThis, "assert", {
  get: () => { assertReads++; return 0 },
  configurable: true,
})

export type * from "./helpers/nonexistent-shapes.js"
assert
{ }

const assertReadsAfterWildcard = assertReads

export type { Square } from "./helpers/nonexistent-shapes.js"
assert
{ }

const assertReadsAfterReExportedList = assertReads

describe("where a type-only export ends under ASI", () => {
  test("a parenthesized call on the line after a specifier list is a statement of its own", () => {
    expect(callsAfterList).toBe(1)
  })

  test("a parenthesized call on the line after a wildcard's module path is a statement of its own", () => {
    expect(callsAfterWildcard).toBe(2)
  })

  test("a regular expression on the line after a module path is a statement of its own", () => {
    expect(callsAfterReExportedList).toBe(3)
  })

  test("a comment that holds a line break ends the export before code on its last line", () => {
    expect(callsAfterCommentWithLineBreak).toBe(4)
  })

  test("assert on the line after a wildcard's module path is read as an identifier", () => {
    expect(assertReadsAfterWildcard).toBe(1)
  })

  test("assert on the line after a specifier list's module path is read as an identifier", () => {
    expect(assertReadsAfterReExportedList).toBe(2)
  })
})
