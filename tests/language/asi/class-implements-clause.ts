/*---
description: A class's implements clause continues across line breaks under ASI
features: [automatic-semicolon-insertion, types-as-comments, classes]
---*/

interface I {
  x: number
}

interface J {
  y: number
}

interface Boxed<T> {
  value: T
}

class Base {
  z = 3
}

describe("implements clause across line breaks under ASI", () => {
  test("line break after a comma", () => {
    class C implements I,
      J {
      x = 1
      y = 2
    }
    const instance = new C()
    expect(instance.x).toBe(1)
    expect(instance.y).toBe(2)
  })

  test("line break before a comma", () => {
    class C implements I
      , J {
      x = 1
      y = 2
    }
    const instance = new C()
    expect(instance.x).toBe(1)
    expect(instance.y).toBe(2)
  })

  test("line breaks after a comma and before the class body", () => {
    class C implements I,
      J
    {
      x = 1
      y = 2
    }
    const instance = new C()
    expect(instance.x).toBe(1)
    expect(instance.y).toBe(2)
  })

  test("line break after a comma that follows type arguments", () => {
    class C implements Boxed<string>,
      I {
      value = "a"
      x = 1
    }
    const instance = new C()
    expect(instance.value).toBe("a")
    expect(instance.x).toBe(1)
  })

  test("line break after a comma in a class with a superclass", () => {
    class C extends Base implements I,
      J {
      x = 1
      y = 2
    }
    const instance = new C()
    expect(instance.z).toBe(3)
    expect(instance.y).toBe(2)
  })

  test("line break after a comma in a class expression", () => {
    const C = class implements I,
      J {
      x = 1
      y = 2
    }
    const instance = new C()
    expect(instance.x).toBe(1)
    expect(instance.y).toBe(2)
  })

  test("the line after the class body is a statement of its own", () => {
    class C implements I,
      J { x = 1; y = 2 }
    const value = new C().y
    expect(value).toBe(2)
  })
})
