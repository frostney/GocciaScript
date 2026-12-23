/*---
description: The type parameters of a method named default are not read as an element
features: [jsx]
---*/

interface Names {
  // prettier-ignore
  export
  default<T>(value: T): T;
}

class Loader implements Names {
  export = "a";
  default<T>(value: T): T {
    return value;
  }
}

test("a method named default with type parameters", () => {
  expect(new Loader().default<string>("a")).toBe("a");
});
