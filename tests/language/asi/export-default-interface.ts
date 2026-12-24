/*---
description: Under ASI export default interface is a declaration wherever its name is, and the statement after its body runs
features: [compat-asi, modules, default-exports, types-as-comments]
---*/

// `export` is only valid at module scope, so the forms are declared here
// rather than inside their tests. The code after each form counts when it
// runs, and the counter is read before the form and after that code, so each
// test sees only what followed its own form.
// TypeScript's parser takes every form here. Its checker merges the
// default-exported interfaces of one module into one declaration, and so
// reports the type parameter lists that differ between them (TS2428).
interface Base { value: number }

let calls = 0
const call = (): void => { calls++ }

const callsBeforeNameOnTheLine = calls

export default interface NameOnTheLine {}
call()

const callsAfterNameOnTheLine = calls
const callsBeforeNameOnNextLine = calls

export default interface
NameOnNextLine {}
call()

const callsAfterNameOnNextLine = calls
const callsBeforeBreakAfterDefault = calls

export default
interface AfterDefault {}
call()

const callsAfterBreakAfterDefault = calls
const callsBeforeBreakAfterName = calls

export default interface AfterName
{}
call()

const callsAfterBreakAfterName = calls
const callsBeforeBreakBeforeBody = calls

export default interface BeforeBody<T> extends Base
{}
call()

const callsAfterBreakBeforeBody = calls
const callsBeforeBreakAtEveryToken = calls

export
default
interface
EveryToken
<T>
extends
Base
{
}
call()

const callsAfterBreakAtEveryToken = calls
const callsBeforeCommentWithLineBreak = calls

export default interface /* a comment that
holds a line break */ BrokenByComment {}
call()

const callsAfterCommentWithLineBreak = calls
const callsBeforeLineComments = calls

export default // a comment to the end of the line
interface // another
LineCommented // and one more
{}
call()

const callsAfterLineComments = calls
const callsBeforeWordNameOnNextLine = calls

// `as` names an interface where its body follows it.
export default interface
as { value: number }
call()

const callsAfterWordNameOnNextLine = calls
const callsBeforeSameLine = calls

export default interface SameLine {} call()

const callsAfterSameLine = calls
const callsBeforeParenthesis = calls

export default interface BeforeParenthesis {}
(call)()

const callsAfterParenthesis = calls
const callsBeforeRegExp = calls

export default interface BeforeRegExp {}
/call/.test("call") && call()

const callsAfterRegExp = calls
const callsBeforeSeveralLines = calls

export default interface SeveralLines {
  point: { x: number; y: number }
  pair: [number, { label: string }]
  lookup: Map<string, Array<Set<number>>>
  method<T>(value: T): { boxed: T }
}
call()

const callsAfterSeveralLines = calls

describe("export default interface under ASI", () => {
  test("the name on the line of interface", () => {
    expect(callsAfterNameOnTheLine - callsBeforeNameOnTheLine).toBe(1)
  })

  test("the name on the line after interface", () => {
    expect(callsAfterNameOnNextLine - callsBeforeNameOnNextLine).toBe(1)
  })

  test("a line break after default", () => {
    expect(callsAfterBreakAfterDefault - callsBeforeBreakAfterDefault).toBe(1)
  })

  test("a line break after the name", () => {
    expect(callsAfterBreakAfterName - callsBeforeBreakAfterName).toBe(1)
  })

  test("a line break before the body, after type parameters and an extends list", () => {
    expect(callsAfterBreakBeforeBody - callsBeforeBreakBeforeBody).toBe(1)
  })

  test("a line break after every token", () => {
    expect(callsAfterBreakAtEveryToken - callsBeforeBreakAtEveryToken).toBe(1)
  })

  test("a comment that holds a line break between interface and the name", () => {
    expect(callsAfterCommentWithLineBreak - callsBeforeCommentWithLineBreak).toBe(1)
  })

  test("a line comment after default, interface and the name", () => {
    expect(callsAfterLineComments - callsBeforeLineComments).toBe(1)
  })

  test("the name as on the line after interface", () => {
    expect(callsAfterWordNameOnNextLine - callsBeforeWordNameOnNextLine).toBe(1)
  })

  test("a statement on the line of the closing brace runs", () => {
    expect(callsAfterSameLine - callsBeforeSameLine).toBe(1)
  })

  test("a parenthesis on the next line starts a statement of its own", () => {
    expect(callsAfterParenthesis - callsBeforeParenthesis).toBe(1)
  })

  test("a slash on the next line starts a regular expression", () => {
    expect(callsAfterRegExp - callsBeforeRegExp).toBe(1)
  })

  test("members over several lines without semicolons are erased", () => {
    expect(callsAfterSeveralLines - callsBeforeSeveralLines).toBe(1)
  })
})
