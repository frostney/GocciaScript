/*---
description: Under ASI with warning-unsupported-features, a skipped var applies the type continuation rule in type positions and expression continuation in initializers
features: [automatic-semicolon-insertion, types-as-comments]
---*/

class Box {
  value = 1
}

describe("ASI on skipped var statements with operator-named words", () => {
  test("a skipped var initializer ending in unique ends at the line break", () => {
    const unique = 1
    let ran = false
    var a = unique
    ran = true

    expect(ran).toBe(true)
  })

  test("a skipped var initializer ending in abstract ends before a new expression on the next line", () => {
    const abstract = 1
    let created = false
    class Item {
      constructor() {
        created = true
      }
    }
    var a = abstract
    new Item()

    expect(created).toBe(true)
  })

  test("a skipped var initializer ending in keyof ends at the line break", () => {
    const keyof = 1
    let ran = false
    var a = keyof
    ran = true

    expect(ran).toBe(true)
  })

  test("a skipped var initializer ending in readonly ends at the line break", () => {
    const readonly = 1
    let ran = false
    var a = readonly
    ran = true

    expect(ran).toBe(true)
  })

  test("a skipped var initializer ending in infer ends at the line break", () => {
    const infer = 1
    let ran = false
    var a = infer
    ran = true

    expect(ran).toBe(true)
  })

  test("a skipped var initializer ending in asserts ends at the line break", () => {
    const asserts = 1
    let ran = false
    var a = asserts
    ran = true

    expect(ran).toBe(true)
  })

  test("a skipped var initializer ending in is ends at the line break", () => {
    const is = 1
    let ran = false
    var a = is
    ran = true

    expect(ran).toBe(true)
  })

  test("a skipped var annotation with keyof continues onto the next line and ends after its operand", () => {
    let ran = false
    var a: keyof
      Box
    ran = true

    expect(ran).toBe(true)
  })

  test("a skipped var annotation with abstract before new continues onto the next line", () => {
    let ran = false
    var a: abstract
      new () => object = Box
    ran = true

    expect(ran).toBe(true)
  })

  test("a skipped var with a generic annotation and an initializer ending in unique ends at the line break", () => {
    const unique = 1
    let ran = false
    var a: Map<string, keyof
      Box> = unique
    ran = true

    expect(ran).toBe(true)
  })

  test("a skipped var annotation ending in typeof is ends at the line break", () => {
    const is = 1
    let ran = false
    var a: typeof is
    ran = true

    expect(ran).toBe(true)
  })

  test("a skipped var arrow initializer keeps a readonly return type across a line break", () => {
    let ran = false
    var f = (a): readonly
      string[] => a
    ran = true

    expect(ran).toBe(true)
  })

  test("a skipped var initializer keeps an as readonly assertion across a line break", () => {
    const x = 1
    let ran = false
    var a = x as readonly
      number[]
    ran = true

    expect(ran).toBe(true)
  })

  test("a skipped var initializer keeps a satisfies readonly assertion across a line break", () => {
    const x = 1
    let ran = false
    var a = x satisfies readonly
      number[]
    ran = true

    expect(ran).toBe(true)
  })

  test("a skipped var new expression followed by division across line breaks stays one skipped statement", () => {
    let ran = false
    var v = new
      Number(1)
      /2/ 1
    ran = true

    expect(ran).toBe(true)
  })

  test("a skipped var initializer ending in keyof swallows a parenthesized call on the next line", () => {
    const keyof = (value: unknown) => value
    let called = false
    let ran = false
    var v = keyof
      (called = true)
    ran = true

    expect(called).toBe(false)
    expect(ran).toBe(true)
  })

  test("a skipped var initializer ending in readonly swallows a parenthesized call on the next line", () => {
    const readonly = (value: unknown) => value
    let called = false
    let ran = false
    var v = readonly
      (called = true)
    ran = true

    expect(called).toBe(false)
    expect(ran).toBe(true)
  })

  test("a skipped var initializer ending in a ternary branch named readonly ends at the line break", () => {
    const cond = false
    const y = 1
    const readonly = 2
    let ran = false
    var a = cond ? (y) : readonly
    ran = true

    expect(ran).toBe(true)
  })

  test("a skipped var initializer ending in an assertion ends before a parenthesized statement on the next line", () => {
    const x = 1
    let ran = false
    var a = x as number
    (ran = true)

    expect(ran).toBe(true)
  })

  test("a skipped var initializer with non-null division ends at the line break", () => {
    const o: { n?: number } = { n: 8 }
    let ran = false
    var a = o.n! / 2
    ran = true

    expect(ran).toBe(true)
  })

  test("a skipped var initializer with parenthesized non-null division ends at the line break", () => {
    const o: { n?: number } = { n: 8 }
    let ran = false
    var a = (o.n! / 2)
    ran = true

    expect(ran).toBe(true)
  })

  test("a skipped var initializer ending in a non-null assertion ends at the line break", () => {
    const o: { n?: number } = { n: 8 }
    let ran = false
    var a = o.n!
    ran = true

    expect(ran).toBe(true)
  })

  test("a skipped var initializer with logical not before a regular expression ends at the line break", () => {
    let ran = false
    var a = !/2/
    ran = true

    expect(ran).toBe(true)
  })

  test("a skipped var whose annotation starts on the line after its colon with an initializer continues", () => {
    type Foo = number
    let ran = false
    var x:
      Foo = 1;
    ran = true;

    expect(ran).toBe(true)
  })

  test("a skipped var whose union annotation starts on the line after its colon continues", () => {
    let ran = false
    var x:
      | "a"
      | "b"
    ran = true

    expect(ran).toBe(true)
  })

  test("a skipped var with a second declarator whose annotation starts on the line after its colon continues", () => {
    type Foo = number
    let ran = false
    var a: number, b:
      Foo
    ran = true

    expect(ran).toBe(true)
  })

  test("a skipped var arrow whose return type starts on the line after its colon continues", () => {
    const o = { a: 1 }
    let ran = false
    var a = (a):
    keyof typeof o => "n"
    ran = true

    expect(ran).toBe(true)
  })

  test("a skipped var arrow returning a function type with a predicate broken across a line continues", () => {
    let ran = false
    var f = (a: number): (b: unknown) => b is
      { a: number } => null as any
    ran = true

    expect(ran).toBe(true)
  })

  test("a skipped var whose as assertion type starts on the next line continues", () => {
    type Foo = number
    let ran = false
    var x = 1 as
      Foo
    ran = true

    expect(ran).toBe(true)
  })

  test("a skipped var whose satisfies type starts on the next line continues", () => {
    type Foo = number
    let ran = false
    var x = 1 satisfies
      Foo
    ran = true

    expect(ran).toBe(true)
  })

  test("a skipped var whose chained as assertion type starts on the next line continues", () => {
    type Foo = number
    let ran = false
    var x = 1 as number as
      Foo
    ran = true

    expect(ran).toBe(true)
  })

  test("a skipped var initializer continues onto a bracket index on the next line", () => {
    const arr = [10, 20]
    let touched = false
    let ran = false
    var a = arr
      [touched = true, 0]
    ran = true

    expect(touched).toBe(false)
    expect(ran).toBe(true)
  })

  test("a skipped var initializer continues onto a leading plus on the next line", () => {
    let touched = false
    let ran = false
    var a = 1
      + (touched = true, 2)
    ran = true

    expect(touched).toBe(false)
    expect(ran).toBe(true)
  })

  test("a skipped var initializer continues onto a leading minus on the next line", () => {
    let touched = false
    let ran = false
    var a = 5
      - (touched = true, 2)
    ran = true

    expect(touched).toBe(false)
    expect(ran).toBe(true)
  })

  test("a skipped var initializer continues onto an optional chain on the next line", () => {
    let touched = false
    const box = { read: () => { touched = true; return 1 } }
    let ran = false
    var a = box
      ?.read()
    ran = true

    expect(touched).toBe(false)
    expect(ran).toBe(true)
  })

  test("a skipped var initializer continues onto a member dot on the next line", () => {
    let touched = false
    const box = { read: () => { touched = true; return 1 } }
    let ran = false
    var a = box
      .read()
    ran = true

    expect(touched).toBe(false)
    expect(ran).toBe(true)
  })

  test("a skipped var initializer continues onto a parenthesized call on the next line", () => {
    const fn = (value: unknown) => value
    let touched = false
    let ran = false
    var a = fn
      (touched = true)
    ran = true

    expect(touched).toBe(false)
    expect(ran).toBe(true)
  })

  test("a skipped var initializer continues onto a tagged template on the next line", () => {
    const tag = (_strings: TemplateStringsArray, value: unknown) => value
    let touched = false
    let ran = false
    var a = tag
      `${touched = true}`
    ran = true

    expect(touched).toBe(false)
    expect(ran).toBe(true)
  })
})
