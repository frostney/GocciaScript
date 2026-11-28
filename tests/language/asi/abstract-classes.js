/*---
description: under ASI, `abstract` modifies a class or member only on the same line; abstract members end at their line break
features: [compat-asi, types-as-comments]
---*/

abstract class Base {
  abstract area(): number
  abstract size: number
  abstract get label(): string
  describe() {
    return "base"
  }
}

test("abstract members without semicolons are erased", () => {
  expect(Object.getOwnPropertyNames(Base.prototype)).toEqual([
    "constructor",
    "describe",
  ])
  expect(Object.keys(new Base())).toEqual([])
})

test("abstract followed by a line break is an identifier statement", () => {
  let abstract = 1
  abstract
  class After {}
  expect(abstract).toBe(1)
  expect(typeof After).toBe("function")
})

test("a modifier word followed by a line break is a field of that name", () => {
  class Fields {
    abstract
    readonly
    size = 2
  }
  expect(Object.keys(new Fields())).toEqual(["abstract", "readonly", "size"])
})
