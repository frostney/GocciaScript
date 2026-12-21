/*---
description: Under ASI an interface declaration goes on across line breaks from its name to its body
features: [compat-asi, types-as-comments]
---*/

// A line break ends no part of an interface's head: after the name, the type
// parameters, `extends`, an entry of the list or its comma, the declaration
// goes on with the next line, as in TypeScript. Each test declares one and
// then runs a statement and a block after it: were the head ended at a line
// break, the body would run as a block of statements, and were the body looked
// for in the wrong place, the statement or the block would be skipped. The
// forms that are refused, such as `interface Shape` with no body, are in
// scripts/test-cli-parser.ts, since a test file cannot hold one.

interface Base { id: number }
interface Pair<T = unknown, U = unknown> { first: T; second: U }

// Types whose names are reserved words can only be reached through a
// namespace, which exports them under those names.
declare namespace words {
  interface Marked { marked: true }
  export { Marked as class, Marked as default, Marked as new }
  export namespace inner {
    interface Deep { deep: true }
    export { Deep as delete, Deep as void }
  }
}

// `export` is only valid at module scope, so the exported and the ambient
// forms are declared here rather than inside their tests. Each form counts the
// statements that ran after its declarations.
let afterExported = 0
let afterAmbient = 0
let afterExportedAmbient = 0

export interface ExportedShape
  extends Base
{
  area(): number
}
afterExported += 1

export interface ExportedPair<T>
  extends Pair<T, { id: string }>,
    Base
{
  third: T
}
afterExported += 1

declare interface AmbientShape
{
  area(): number
}
afterAmbient += 1

declare interface AmbientPair<T> extends Pair<T, Pair<T, Pair<T>>>
{
  third: T
}
afterAmbient += 1

export declare interface ExportedAmbientShape<T = {}>
  extends Base, words.class
{
  area(): T
}
afterExportedAmbient += 1

describe("the body of an interface under ASI", () => {
  test("may start on the line after the name", () => {
    let ran = 0
    interface Shape
    {
      area(): number
    }
    ran += 1
    { ran += 1 }
    expect(ran).toBe(2)
  })

  test("may start after blank lines and comments", () => {
    let ran = 0
    interface Shape // the body is further down

    /* and
       further */
    {
      area(): number
    }
    ran += 1
    { ran += 1 }
    expect(ran).toBe(2)
  })

  test("may start on the line after the type parameters", () => {
    let ran = 0
    interface Shape<T extends Base = Base>
    {
      value: T
    }
    ran += 1
    { ran += 1 }
    expect(ran).toBe(2)
  })

  test("may start on the line after the extends list", () => {
    let ran = 0
    interface Shape extends Base, Pair<number>
    {
      a: 1
    }
    ran += 1
    { ran += 1 }
    expect(ran).toBe(2)
  })

  test("ends at its closing brace, so a statement may follow on its line", () => {
    let ran = 0
    interface Shape { box: { width: number; label: `{${string}}` }; mark: "}" } ran += 1
    { ran += 1 }
    expect(ran).toBe(2)
  })
})

describe("the type parameters of an interface under ASI", () => {
  test("may start on the line after the name", () => {
    let ran = 0
    interface Shape
      <T>
    {
      value: T
    }
    ran += 1
    { ran += 1 }
    expect(ran).toBe(2)
  })

  test("may span lines and hold an object type, which is not the body", () => {
    let ran = 0
    interface Shape<
      T extends { id: number } = { id: number },
      U = {}
    > {
      value: T
      other: U
    }
    ran += 1
    { ran += 1 }
    expect(ran).toBe(2)
  })

  test("take the variance modifiers in and out", () => {
    let ran = 0
    interface Sink<in T> { take(value: T): void }
    interface Source<out T> { give(): T }
    interface Channel<in out T> { swap(value: T): T }
    ran += 1
    { ran += 1 }
    expect(ran).toBe(2)
  })

  test("may end in a >> or a >>> that closes nested lists", () => {
    let ran = 0
    interface Two<T extends Pair<Pair<number>>> { value: T }
    interface Three<T = Pair<Pair<Pair<number>>>>
    {
      value: T
    }
    ran += 1
    { ran += 1 }
    expect(ran).toBe(2)
  })
})

describe("the extends list of an interface under ASI", () => {
  test("may start on the line after the name", () => {
    let ran = 0
    interface Shape
      extends Base
    {
      a: 1
    }
    ran += 1
    { ran += 1 }
    expect(ran).toBe(2)
  })

  test("may start on the line after the type parameters", () => {
    let ran = 0
    interface Shape<T>
      extends Pair<T>
    {
      a: T
    }
    ran += 1
    { ran += 1 }
    expect(ran).toBe(2)
  })

  test("may have its first name on the line after extends", () => {
    let ran = 0
    interface Shape extends
      Base
    {
      a: 1
    }
    ran += 1
    { ran += 1 }
    expect(ran).toBe(2)
  })

  test("may have a name on each line, with the comma before or after the line break", () => {
    let ran = 0
    interface Shape extends Base,
      Pair<number>
      , words.class
    {
      a: 1
    }
    ran += 1
    { ran += 1 }
    expect(ran).toBe(2)
  })

  test("may have a name's type arguments on the line after it", () => {
    let ran = 0
    interface Shape extends Pair
      <number, { id: string }>
    {
      a: 1
    }
    ran += 1
    { ran += 1 }
    expect(ran).toBe(2)
  })

  test("may break a qualified name before or after its dot", () => {
    let ran = 0
    interface Shape extends words.
      class, words
      .inner
      .delete
    {
      a: 1
    }
    ran += 1
    { ran += 1 }
    expect(ran).toBe(2)
  })

  test("holds qualified names whose parts after the first are reserved words", () => {
    let ran = 0
    interface Shape extends words.class, words.default, words.new, words.inner.void { a: 1 }
    ran += 1
    { ran += 1 }
    expect(ran).toBe(2)
  })

  test("may hold an object type and a template literal type in a type argument before the line break", () => {
    let ran = 0
    interface Shape extends Pair<{ id: string }, `{${string}}`>
    {
      a: 1
    }
    ran += 1
    { ran += 1 }
    expect(ran).toBe(2)
  })

  test("may hold a slash in a type argument before the line break", () => {
    let ran = 0
    interface Slashed extends Pair<"a/b", "/">
    {
      a: 1
    }
    ran += 1
    { ran += 1 }
    expect(ran).toBe(2)
  })

  test("may end a type argument list in a >> or a >>>", () => {
    let ran = 0
    interface Two extends Pair<Pair<number>>
    {
      a: 1
    }
    interface Three extends Pair<Pair<Pair<number>>> {}
    ran += 1
    { ran += 1 }
    expect(ran).toBe(2)
  })
})

describe("where an interface declaration stands under ASI", () => {
  test("in a block", () => {
    let ran = 0
    {
      interface Shape
        extends Base
      {
        a: 1
      }
      ran += 1
    }
    { ran += 1 }
    expect(ran).toBe(2)
  })

  test("in the body of an arrow function", () => {
    const inFunction = (): number => {
      interface Shape<T> extends Pair<T>
      {
        a: T
      }
      return 1
    }
    expect(inFunction()).toBe(1)
  })

  test("after export at the top level", () => {
    expect(afterExported).toBe(2)
  })

  test("after declare at the top level", () => {
    expect(afterAmbient).toBe(2)
  })

  test("after export declare at the top level", () => {
    expect(afterExportedAmbient).toBe(1)
  })
})
