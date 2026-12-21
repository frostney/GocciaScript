/*---
description: Under ASI a declared enum, class or function is skipped where its name follows the keyword, on its line or a later one
features: [compat-asi, types-as-comments]
---*/

// `export` is only valid at module scope, so the exported forms are declared
// here rather than inside their tests.
export declare enum
ExportedColor { Red, Green }

const afterExportedEnum = 1

export declare class
ExportedWidget { render(): void }

const afterExportedClass = 2

export declare function
exportedGreet(name: string): void

const afterExportedFunction = 3

export declare function*
exportedWalk(): Generator<number>

const afterExportedGenerator = 4

describe("a declared enum, class or function with its name on a later line under ASI", () => {
  test("a declared enum's name may be on the line after enum", () => {
    declare enum
      Color { Red, Green }

    expect(typeof Color).toBe("undefined")
  })

  test("a declared enum's name and body may each be on a line of their own", () => {
    declare enum
    Color
    { Red, Green }

    expect(typeof Color).toBe("undefined")
  })

  test("a declared const enum's name may be on the line after enum", () => {
    declare const enum
      Size { Small, Large }

    expect(typeof Size).toBe("undefined")
  })

  test("a declared class's name may be on the line after class", () => {
    declare class
      Widget { render(): void }

    expect(typeof Widget).toBe("undefined")
  })

  test("a declared class's name and body may each be on a line of their own", () => {
    declare class
    Widget
    { render(): void }

    expect(typeof Widget).toBe("undefined")
  })

  test("an exported declared enum's name may be on the line after enum", () => {
    expect(afterExportedEnum).toBe(1)
    expect(typeof ExportedColor).toBe("undefined")
  })

  test("an exported declared class's name may be on the line after class", () => {
    expect(afterExportedClass).toBe(2)
    expect(typeof ExportedWidget).toBe("undefined")
  })

  test("an exported declared function's name may be on the line after function", () => {
    expect(afterExportedFunction).toBe(3)
    expect(typeof exportedGreet).toBe("undefined")
  })

  test("an exported declared generator's name may be on the line after its star", () => {
    expect(afterExportedGenerator).toBe(4)
    expect(typeof exportedWalk).toBe("undefined")
  })

  test("a declared function's name may be on the line after function", () => {
    declare function
      greet(name: string): void

    expect(typeof greet).toBe("undefined")
  })

  test("a declared generator's name may be on the line after its star", () => {
    declare function*
      walk(): Generator<number>

    expect(typeof walk).toBe("undefined")
  })

  test("the statement after a declared generator with its name on a later line runs", () => {
    const seen: string[] = []
    declare function*
      walk(): Generator<number>
    seen.push("after")

    expect(seen).toEqual(["after"])
  })

  test("a declared class named implements may have its body on the next line, as before", () => {
    declare class implements
    {}
    const after = 5

    expect(after).toBe(5)
  })

  test("a blank line may stand between enum and its name", () => {
    declare enum

      Color { Red, Green }

    expect(typeof Color).toBe("undefined")
  })

  test("a comment may end the line between class and its name", () => {
    declare class // named
      Widget { render(): void }

    expect(typeof Widget).toBe("undefined")
  })
})

describe("what follows a declared enum, class or function under ASI", () => {
  test("the block after a declared enum runs", () => {
    const seen: string[] = []
    declare enum Color { Red, Green }
    { seen.push("block") }

    expect(seen).toEqual(["block"])
  })

  test("the block after a declared class runs", () => {
    const seen: string[] = []
    declare class Widget { render(): void }
    { seen.push("block") }

    expect(seen).toEqual(["block"])
  })

  test("the statement after declared overload signatures runs", () => {
    declare function pick(value: number): number
    declare function pick(value: string): string
    const after = typeof pick

    expect(after).toBe("undefined")
  })
})

describe("words that name a declared enum, class or function under ASI", () => {
  test("a declared enum may be named as", () => {
    const as = 1
    declare enum as { A }

    expect(as).toBe(1)
  })

  test("a declared class may be named as", () => {
    const as = 2
    declare class as { m(): void }

    expect(as).toBe(2)
  })

  test("a declared function may be named as", () => {
    const as = 3
    declare function as(value: number): void

    expect(as).toBe(3)
  })

  test("a declared enum may be named from", () => {
    const from = 4
    declare enum from { A }

    expect(from).toBe(4)
  })

  test("a declared class may be named from", () => {
    const from = 5
    declare class from { m(): void }

    expect(from).toBe(5)
  })

  test("a declared function may be named from", () => {
    const from = 6
    declare function from(value: number): void

    expect(from).toBe(6)
  })

  test("a declared enum may be named let", () => {
    declare enum let { A }
    const after = 7

    expect(after).toBe(7)
  })

  test("a declared class may be named let", () => {
    declare class let { m(): void }
    const after = 8

    expect(after).toBe(8)
  })

  test("a declared function may be named let", () => {
    declare function let(value: number): void
    const after = 9

    expect(after).toBe(9)
  })

  test("a declared enum may be named static", () => {
    declare enum static { A }
    const after = 10

    expect(after).toBe(10)
  })

  test("a declared class may be named static", () => {
    declare class static { m(): void }
    const after = 11

    expect(after).toBe(11)
  })

  test("a declared function may be named static", () => {
    declare function static(value: number): void
    const after = 12

    expect(after).toBe(12)
  })
})
