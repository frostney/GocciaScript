/*---
description: A computed optional method's type parameters on the line after a method signature are its own, whatever word its return type ends in
features: [jsx, types-as-comments]
---*/

const k = "k";

// prettier-ignore
test("a computed optional method after a signature with no semicolon", () => {
  class C {
    m(): void
    [k]?<T>(t: T): T
    n(): () => void
    [k + "n"]?<T>(t: T): T
    o(): string
    [k + "o"]?<T>(t: T): T
  }
  expect(typeof new C()).toBe("object");
});
