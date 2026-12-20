/*---
description: Under ASI an exported type alias starts where its name is on the keyword's line
features: [compat-asi, types-as-comments]
---*/

// `export` is only valid at module scope, so the exported forms are declared
// here rather than inside their tests.
export type Id = string | number

const afterAlias = 1

export type from = string

const afterAliasNamedFrom = 2

export type /* named */ Commented = string

const afterCommentedAlias = 3

type Local = number
export type { Local }

const afterList = 4

export declare type Declared = string

const afterDeclaredAlias = 5

export declare interface Shape
{
  area(): number
}

const afterDeclaredInterface = 6

export type * from "./helpers/nonexistent-star.js"

const afterWildcard = 7

export type * as Everything from "./helpers/nonexistent-star.js"

const afterNamedWildcard = 8

describe("exported type aliases under ASI", () => {
  test("the name on the keyword's line starts an alias", () => {
    expect(afterAlias).toBe(1)
  })

  test("an alias may be named from", () => {
    expect(afterAliasNamedFrom).toBe(2)
  })

  test("a comment between the keyword and a name on its line does not end the statement", () => {
    expect(afterCommentedAlias).toBe(3)
  })

  test("a specifier list after export type is erased", () => {
    expect(afterList).toBe(4)
  })

  test("an exported ambient type alias is erased", () => {
    expect(afterDeclaredAlias).toBe(5)
  })

  test("an exported ambient interface's body may start on the line after its name", () => {
    expect(afterDeclaredInterface).toBe(6)
  })

  test("a wildcard after export type is erased", () => {
    expect(afterWildcard).toBe(7)
  })

  test("a named wildcard after export type is erased", () => {
    expect(afterNamedWildcard).toBe(8)
  })
})
