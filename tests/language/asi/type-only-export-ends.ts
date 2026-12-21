/*---
description: Under ASI a type-only export ends at its semicolon, or at a line break before a token that cannot continue it
features: [compat-asi, types-as-comments]
---*/

// `export` is only valid at module scope, so the forms are declared here
// rather than inside their tests. No module named here exists: a type-only
// export is erased whole, so nothing tries to load one. The code after each
// form counts when it runs, and the counter is read before the form and after
// that code, so each test sees only what followed its own form.
type Shape = { sides: number }

let calls = 0
const call = () => { calls++ }

const callsBeforeList = calls

export type { Shape }
(call)()

const callsAfterList = calls
const callsBeforeWildcard = calls

export type * from "./helpers/nonexistent-shapes.js"
(call)()

const callsAfterWildcard = calls
const callsBeforeReExportedList = calls

export type { Circle } from "./helpers/nonexistent-shapes.js"
/shape/.test("shape") && call()

const callsAfterReExportedList = calls
const callsBeforeCommentWithLineBreak = calls

export type { Shape as AfterComment } /* a comment that
holds a line break */ call()

const callsAfterCommentWithLineBreak = calls
const callsBeforeListWithSemicolon = calls

export type { Shape as BeforeSemicolon }; call()

const callsAfterListWithSemicolon = calls
const callsBeforeWildcardWithSemicolon = calls

export type * from "./helpers/nonexistent-shapes.js"; call()

const callsAfterWildcardWithSemicolon = calls

// `assert` begins an assert clause only on the line of the module path. On
// the next line it is an identifier, read here through a getter on the
// global object, and the braces after it are a block.
let assertReads = 0
Object.defineProperty(globalThis, "assert", {
  get: () => { assertReads++; return 0 },
  configurable: true,
})

const assertReadsBeforeWildcard = assertReads

export type * from "./helpers/nonexistent-shapes.js"
assert
{ }

const assertReadsAfterWildcard = assertReads
const assertReadsBeforeReExportedList = assertReads

export type { Square } from "./helpers/nonexistent-shapes.js"
assert
{ }

const assertReadsAfterReExportedList = assertReads

describe("where a type-only export ends under ASI", () => {
  test("a parenthesized call on the line after a specifier list is a statement of its own", () => {
    expect(callsAfterList - callsBeforeList).toBe(1)
  })

  test("a parenthesized call on the line after a wildcard's module path is a statement of its own", () => {
    expect(callsAfterWildcard - callsBeforeWildcard).toBe(1)
  })

  test("a regular expression on the line after a module path is a statement of its own", () => {
    expect(callsAfterReExportedList - callsBeforeReExportedList).toBe(1)
  })

  test("a comment that holds a line break ends the export before code on its last line", () => {
    expect(callsAfterCommentWithLineBreak - callsBeforeCommentWithLineBreak).toBe(1)
  })

  test("a semicolon ends a specifier list before a call on its line", () => {
    expect(callsAfterListWithSemicolon - callsBeforeListWithSemicolon).toBe(1)
  })

  test("a semicolon ends a wildcard's module path before a call on its line", () => {
    expect(callsAfterWildcardWithSemicolon - callsBeforeWildcardWithSemicolon).toBe(1)
  })

  test("assert on the line after a wildcard's module path is read as an identifier", () => {
    expect(assertReadsAfterWildcard - assertReadsBeforeWildcard).toBe(1)
  })

  test("assert on the line after a specifier list's module path is read as an identifier", () => {
    expect(assertReadsAfterReExportedList - assertReadsBeforeReExportedList).toBe(1)
  })
})
