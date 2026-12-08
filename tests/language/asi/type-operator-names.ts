/*---
description: Under ASI, a line break ends a type after a name spelled like a type operator, while an operator that expects an operand continues onto the next line
features: [automatic-semicolon-insertion, types-as-comments]
---*/

class Box {
  value = 1
}

describe("ASI after a type ending in a word spelled like a type operator", () => {
  test("a type query of a binding named is ends at the line break", () => {
    const is = 1
    let x = 1
    let v: typeof is
    x = 5

    expect(x).toBe(5)
    expect(v).toBeUndefined()
  })

  test("a type query of a binding named keyof ends at the line break", () => {
    const keyof = 1
    let x = 1
    let v: typeof keyof
    x = 5

    expect(x).toBe(5)
    expect(v).toBeUndefined()
  })

  test("a type query of a binding named readonly ends at the line break", () => {
    const readonly = 1
    let x = 1
    let v: typeof readonly
    x = 5

    expect(x).toBe(5)
    expect(v).toBeUndefined()
  })

  test("a type query of a binding named infer ends at the line break", () => {
    const infer = 1
    let x = 1
    let v: typeof infer
    x = 5

    expect(x).toBe(5)
    expect(v).toBeUndefined()
  })

  test("a type query of a binding named asserts ends at the line break", () => {
    const asserts = 1
    let x = 1
    let v: typeof asserts
    x = 5

    expect(x).toBe(5)
    expect(v).toBeUndefined()
  })

  test("a type query of a binding named abstract ends before a new statement", () => {
    let created = false
    class Item {
      constructor() {
        created = true
      }
    }
    const abstract = 1
    let v: typeof abstract
    new Item()

    expect(created).toBe(true)
    expect(v).toBeUndefined()
  })

  test("a type query of a member named keyof ends at the line break", () => {
    const ns = { keyof: 1 }
    let x = 1
    let v: typeof ns.keyof
    x = 5

    expect(x).toBe(5)
    expect(v).toBeUndefined()
  })

  test("a type query of a member named is ends at the line break", () => {
    const ns = { is: 1 }
    let x = 1
    let v: typeof ns.is
    x = 5

    expect(x).toBe(5)
    expect(v).toBeUndefined()
  })

  test("a type query of a member named typeof ends at the line break", () => {
    const ns = { typeof: 1 }
    let x = 1
    let v: typeof ns.typeof
    x = 5

    expect(x).toBe(5)
    expect(v).toBeUndefined()
  })

  test("a type query of a member named extends ends at the line break", () => {
    const ns = { extends: 1 }
    let x = 1
    let v: typeof ns.extends
    x = 5

    expect(x).toBe(5)
    expect(v).toBeUndefined()
  })

  test("a type named asserts ends before a parenthesized statement on the next line", () => {
    type asserts = number
    let x = 1
    let v: asserts
    (x = 5)

    expect(x).toBe(5)
    expect(v).toBeUndefined()
  })

  test("a type named asserts ends before an assignment on the next line", () => {
    type asserts = number
    let x = 1
    let v: asserts
    x = 5

    expect(x).toBe(5)
    expect(v).toBeUndefined()
  })

  test("a type named is ends at the line break", () => {
    type is = number
    let x = 1
    let v: is
    x = 5

    expect(x).toBe(5)
    expect(v).toBeUndefined()
  })

  test("a union ending in a type named is ends at the line break", () => {
    type is = number
    let x = 1
    let v: string | is
    x = 5

    expect(x).toBe(5)
    expect(v).toBeUndefined()
  })

  test("keyof applied to a type named is ends at the line break", () => {
    type is = { a: number }
    let x = 1
    let v: keyof is
    x = 5

    expect(x).toBe(5)
    expect(v).toBeUndefined()
  })

  test("readonly applied to a type named is ends at the line break", () => {
    type is = number[]
    let x = 1
    let v: readonly is
    x = 5

    expect(x).toBe(5)
    expect(v).toBeUndefined()
  })

  test("a type named abstract ends before a non-new statement on the next line", () => {
    type abstract = number
    let x = 1
    let v: abstract
    x = 5

    expect(x).toBe(5)
    expect(v).toBeUndefined()
  })

  test("a type named out ends at the line break", () => {
    type out = number
    let x = 1
    let v: out
    x = 5

    expect(x).toBe(5)
    expect(v).toBeUndefined()
  })

  test("a type named declare ends at the line break", () => {
    type declare = number
    let x = 1
    let v: declare
    x = 5

    expect(x).toBe(5)
    expect(v).toBeUndefined()
  })

  test("a type ending in const ends before a parenthesized statement on the next line", () => {
    let x = 0
    let v: const
    (x = 5)

    expect(x).toBe(5)
    expect(v).toBeUndefined()
  })

  test("a type ending in in ends before a parenthesized statement on the next line", () => {
    let x = 0
    let v: in
    (x = 5)

    expect(x).toBe(5)
    expect(v).toBeUndefined()
  })

  test("a function type ending in asserts unique ends at the line break", () => {
    let x = 0
    let guard: (unique: unknown) => asserts unique
    x = 5

    expect(x).toBe(5)
    expect(guard).toBeUndefined()
  })

  test("a function type ending in asserts keyof ends at the line break", () => {
    let x = 0
    let guard: (keyof: unknown) => asserts keyof
    x = 5

    expect(x).toBe(5)
    expect(guard).toBeUndefined()
  })

  test("an asserted type query of a binding named is ends at the line break", () => {
    const is = 4
    let x = 1
    const v = 5 as typeof is
    x = 5

    expect(x).toBe(5)
    expect(v).toBe(5)
  })

  test("an asserted type query of a member named keyof ends at the line break", () => {
    const ns = { keyof: 4 }
    let x = 1
    const v = 5 as typeof ns.keyof
    x = 5

    expect(x).toBe(5)
    expect(v).toBe(5)
  })

  test("an asserted type named asserts ends before a parenthesized statement", () => {
    type asserts = number
    let x = 1
    const v = 5 as asserts
    (x = 5)

    expect(x).toBe(5)
    expect(v).toBe(5)
  })

  test("a type alias ending in typeof is ends at the line break", () => {
    const is = 1
    let x = 1
    type Query = typeof is
    x = 5

    expect(x).toBe(5)
  })

  test("a type alias ending in typeof ns.keyof ends at the line break", () => {
    const ns = { keyof: 1 }
    let x = 1
    type Member = typeof ns.keyof
    x = 5

    expect(x).toBe(5)
  })

  test("a type alias ending in asserts ends at the line break", () => {
    type asserts = number
    let x = 1
    type Alias = asserts
    (x = 5)

    expect(x).toBe(5)
  })
})

describe("ASI across a type operator expecting its operand", () => {
  test("abstract before new on the next line continues the constructor type", () => {
    let a: abstract
      new () => object = Box

    expect(a === Box).toBe(true)
  })

  test("abstract before generic new on the next line continues the constructor type", () => {
    let a: abstract
      new <T>() => object = Box

    expect(a === Box).toBe(true)
  })

  test("asserted abstract before new on the next line continues the constructor type", () => {
    const a = Box as abstract
      new () => object

    expect(a === Box).toBe(true)
  })

  test("a type alias with abstract before new on the next line is erased whole", () => {
    let ran = false
    type Maker = abstract
      new () => object
    ran = true

    expect(ran).toBe(true)
  })

  test("new before constructor parameters on the next line continues the type", () => {
    let a: new
      () => object = Box

    expect(a === Box).toBe(true)
  })

  test("unique before symbol on the next line continues the type", () => {
    const tag = Symbol("tag")
    let a: unique
      symbol = tag

    expect(a === tag).toBe(true)
  })

  test("keyof keeps its operand across a line break", () => {
    let key: keyof
      Box = "value"

    expect(key).toBe("value")
  })

  test("readonly keeps its operand across a line break", () => {
    let items: readonly
      number[] = [1, 2]

    expect(items[1]).toBe(2)
  })

  test("infer keeps its operand across a line break", () => {
    let item: number extends infer
      U ? U : never = 3

    expect(item).toBe(3)
  })

  test("a type predicate keeps its type across a line break", () => {
    const isText = (value: unknown): value is
      string => typeof value === "string"

    expect(isText("ok")).toBe(true)
  })

  test("an asserts type predicate keeps its type across a line break", () => {
    const check = (value: unknown): asserts value is
      string => {}

    expect(typeof check).toBe("function")
  })

  test("a this type predicate keeps its type across a line break", () => {
    class Holder {
      isHolder(): this is
        Holder {
        return true
      }
    }

    expect(new Holder().isHolder()).toBe(true)
  })

  test("a type predicate for a parameter named out keeps its type across a line break", () => {
    const isText = (out: unknown): out is
      string => typeof out === "string"

    expect(isText("ok")).toBe(true)
  })

  test("a type predicate for a parameter named declare keeps its type across a line break", () => {
    const isText = (declare: unknown): declare is
      string => typeof declare === "string"

    expect(isText("ok")).toBe(true)
  })

  test("a type predicate for a parameter named abstract keeps its type across a line break", () => {
    const isText = (abstract: unknown): abstract is
      string => typeof abstract === "string"

    expect(isText("ok")).toBe(true)
  })

  test("a type predicate for a parameter named is keeps its type across a line break", () => {
    const isText = (is: unknown): is is
      string => typeof is === "string"

    expect(isText("ok")).toBe(true)
  })

  test("a type predicate for a parameter named satisfies keeps its type across a line break", () => {
    const isText = (satisfies: unknown): satisfies is
      string => typeof satisfies === "string"

    expect(isText("ok")).toBe(true)
  })

  test("a type predicate for a parameter named keyof keeps its type across a line break", () => {
    const isText = (keyof: unknown): keyof is
      string => typeof keyof === "string"

    expect(isText("ok")).toBe(true)
  })

  test("a type predicate for a parameter named asserts keeps its type across a line break", () => {
    const isText = (asserts: unknown): asserts is
      string => typeof asserts === "string"

    expect(isText("ok")).toBe(true)
  })

  test("an asserts type predicate targeting keyof keeps its type across a line break", () => {
    const check = (keyof: unknown): asserts keyof is
      string => {}

    expect(typeof check).toBe("function")
  })

  test("a function type predicate targeting keyof keeps its type across a line break", () => {
    let guard: (keyof: unknown) => keyof is
      string = () => true

    expect(guard("ok")).toBe(true)
  })

  test("an ambient function with a keyof predicate keeps its type across a line break", () => {
    declare function check(keyof: any): keyof is
      string
    let ran = 1

    expect(ran).toBe(1)
  })

  test("an ambient function with an asserts keyof predicate keeps its type across a line break", () => {
    declare function check(keyof: any): asserts keyof is
      string
    let ran = 1

    expect(ran).toBe(1)
  })

  test("an ambient function ending in asserts unique ends at the line break", () => {
    let x = 0
    declare function check(unique: unknown): asserts unique
    x = 5

    expect(x).toBe(5)
  })

  test("a mapped type key continues after in across a line break", () => {
    let mapped: { [K in
      string]: number } = { a: 1 }

    expect(mapped.a).toBe(1)
  })
})

describe("ASI where qualified names meet operator-spelled words", () => {
  test("an asserted type query of is broken before its dot continues on the next line", () => {
    const is = { x: 1 }
    const value = 5 as typeof is
      .x

    expect(value).toBe(5)
  })

  test("a qualified name broken before a member named keyof ends at the following line break", () => {
    const ns = { keyof: 1 }
    let x = 1
    let v: typeof ns
      .keyof
    x = 5

    expect(x).toBe(5)
    expect(v).toBeUndefined()
  })

  test("a qualified name broken before a member named is ends at the following line break", () => {
    const ns = { is: 1 }
    let x = 1
    let v: typeof ns
      .is
    x = 5

    expect(x).toBe(5)
    expect(v).toBeUndefined()
  })

  test("a qualified name broken before a member named asserts ends before a parenthesized statement", () => {
    const ns = { asserts: 1 }
    let x = 1
    let v: typeof ns
      .asserts
    (x = 5)

    expect(x).toBe(5)
    expect(v).toBeUndefined()
  })

  test("an asserted type query of is broken before a member named keyof ends at the following line break", () => {
    const is = { keyof: 1 }
    let x = 1
    const v = 5 as typeof is
      .keyof
    x = 5

    expect(x).toBe(5)
    expect(v).toBe(5)
  })

  test("an asserted qualified name broken before a member named is ends at the following line break", () => {
    const ns = { is: 1 }
    let x = 1
    const v = 5 as typeof ns
      .is
    x = 5

    expect(x).toBe(5)
    expect(v).toBe(5)
  })

  test("a type alias broken before a member named keyof ends at the following line break", () => {
    const ns = { keyof: 1 }
    let x = 1
    type Member = typeof ns
      .keyof
    x = 5

    expect(x).toBe(5)
  })

  test("a type alias broken before a member named asserts ends before a parenthesized statement", () => {
    const ns = { asserts: 1 }
    let x = 1
    type Member = typeof ns
      .asserts
    (x = 5)

    expect(x).toBe(5)
  })

  test("an import type broken before a member named keyof ends at the following line break", () => {
    let x = 1
    let v: import("shapes")
      .keyof
    x = 5

    expect(x).toBe(5)
    expect(v).toBeUndefined()
  })

  test("a type query broken across lines before is and a member named keyof ends at the line break", () => {
    const is = { keyof: 1 }
    let x = 1
    let v: typeof
      is
      .keyof
    x = 5

    expect(x).toBe(5)
    expect(v).toBeUndefined()
  })

  test("a type query broken across lines before this and a member named keyof ends at the line break", () => {
    class Holder {
      keyof = 1
      read() {
        let x = 1
        let v: typeof
          this
          .keyof
        x = 5
        return [x, v]
      }
    }

    const [x, v] = new Holder().read()
    expect(x).toBe(5)
    expect(v).toBeUndefined()
  })

  test("a method return type broken before a member named keyof ends before the body", () => {
    const is = { keyof: 1 }
    class Reader {
      read(): typeof is
        .keyof {
        return 1
      }
    }

    expect(new Reader().read()).toBe(1)
  })

  test("a qualified name broken after its dot before a member named keyof ends at the following line break", () => {
    const ns = { keyof: 1 }
    let x = 1
    let v: typeof ns.
      keyof
    x = 5

    expect(x).toBe(5)
    expect(v).toBeUndefined()
  })

  test("a qualified name broken after its dot before a member named asserts ends before a parenthesized statement", () => {
    const ns = { asserts: 1 }
    let x = 1
    let v: typeof ns.
      asserts
    (x = 5)

    expect(x).toBe(5)
    expect(v).toBeUndefined()
  })

  test("an asserted qualified name broken after its dot before a member named is ends at the following line break", () => {
    const ns = { is: 1 }
    let x = 1
    const v = 5 as typeof ns.
      is
    x = 5

    expect(x).toBe(5)
    expect(v).toBe(5)
  })

  test("a type alias broken after its dot before a member named keyof ends at the following line break", () => {
    const ns = { keyof: 1 }
    let x = 1
    type Member = typeof ns.
      keyof
    x = 5

    expect(x).toBe(5)
  })

  test("a type alias broken after its dot before a member named asserts ends before a parenthesized statement", () => {
    const ns = { asserts: 1 }
    let x = 1
    type Member = typeof ns.
      asserts
    (x = 5)

    expect(x).toBe(5)
  })

  test("a method return type broken after its dot before a member named keyof ends before the body", () => {
    const is = { keyof: 1 }
    class Reader {
      read(): typeof is.
        keyof {
        return 1
      }
    }

    expect(new Reader().read()).toBe(1)
  })

  test("an ambient let binding named unique ends at the line break", () => {
    let ran = false
    declare let unique
    ran = true

    expect(ran).toBe(true)
  })

  test("an ambient let binding named abstract ends before a new expression on the next line", () => {
    let created = false
    class Item {
      constructor() {
        created = true
      }
    }
    declare let abstract
    new Item()

    expect(created).toBe(true)
  })

  test("an ambient let binding named keyof ends at the line break", () => {
    let ran = false
    declare let keyof
    ran = true

    expect(ran).toBe(true)
  })

  test("an ambient let binding named readonly ends at the line break", () => {
    let ran = false
    declare let readonly
    ran = true

    expect(ran).toBe(true)
  })

  test("an ambient const binding named unique ends at the line break", () => {
    let ran = false
    declare const unique
    ran = true

    expect(ran).toBe(true)
  })

  test("an ambient var binding named unique ends at the line break", () => {
    let ran = false
    declare var unique
    ran = true

    expect(ran).toBe(true)
  })

  test("an ambient function named unique ends at the line break", () => {
    let ran = false
    declare function unique(): void
    ran = true

    expect(ran).toBe(true)
  })

  test("an ambient function returning an asserts predicate with is on the next line ends after its type", () => {
    let ran = false
    declare function check(x: unknown): asserts x
      is string
    ran = true

    expect(ran).toBe(true)
  })

  test("keyof applied to a type named abstract ends before a new expression on the next line", () => {
    type abstract = { a: number }
    let x = 0
    let v: keyof abstract
    new Number(x = 5)

    expect(x).toBe(5)
    expect(v).toBeUndefined()
  })

  test("a type alias to keyof abstract ends before a new expression on the next line", () => {
    type abstract = { a: number }
    let x = 0
    type Key = keyof abstract
    new Number(x = 5)

    expect(x).toBe(5)
  })

  test("a class field typed as keyof abstract ends before a field named new on the next line", () => {
    type abstract = { a: number }
    class Holder {
      f?: keyof abstract
      new = 5
    }

    expect(new Holder().new).toBe(5)
  })

  test("readonly applied to a type named abstract ends before a new expression on the next line", () => {
    type abstract = number[]
    let x = 0
    let v: readonly abstract
    new Number(x = 5)

    expect(x).toBe(5)
    expect(v).toBeUndefined()
  })

  test("a type predicate with an abstract constructor type broken before new continues onto the next line", () => {
    const isCtor = (value: unknown): value is abstract
      new () => object => typeof value === "function"

    expect(isCtor(Box)).toBe(true)
  })

  test("an object type with an abstract property before a member named new keeps both members", () => {
    let v: {
      abstract
      new: number
    } = { abstract: 1, new: 2 }

    expect(v.new).toBe(2)
  })

  test("an object type with an abstract construct signature on one line parses", () => {
    let v: { abstract new(): object } = Box

    expect(v).toBe(Box)
  })

  test("an ambient const with a multi-line union starting on the line after its colon continues", () => {
    let ran = false
    declare const x:
      | "a"
      | "b"
    ran = true

    expect(ran).toBe(true)
  })

  test("an ambient const with a function type starting on the line after its colon continues", () => {
    let ran = false
    declare const x:
      (a: number) => void
    ran = true

    expect(ran).toBe(true)
  })

  test("an ambient const with an object type starting on the line after its colon continues", () => {
    let ran = false
    declare const x:
      { a: number }
    ran = true

    expect(ran).toBe(true)
  })

  test("an ambient const with an abstract constructor type starting on the line after its colon continues", () => {
    let ran = false
    declare const x:
      abstract new () => object
    ran = true

    expect(ran).toBe(true)
  })

  test("an ambient function whose return type starts on the line after its colon continues", () => {
    type Foo = number
    let ran = false
    declare function f():
      Foo;
    ran = true;

    expect(ran).toBe(true)
  })

  test("an ambient let with a second declarator whose type starts on the line after its colon continues", () => {
    let ran = false
    declare let a: number, b:
      string
    ran = true

    expect(ran).toBe(true)
  })

  test("a bare type identifier followed by an assignment on the next line runs the assignment", () => {
    const type = 1
    let value = 0
    type
    value = 2

    expect(type).toBe(1)
    expect(value).toBe(2)
  })
})
