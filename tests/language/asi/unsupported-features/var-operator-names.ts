/*---
description: Under ASI with warning-unsupported-features, a skipped var initializer ends where JavaScript ends while a type annotation inside it still follows the type continuation rule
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
})
