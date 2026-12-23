/*---
description: The type parameters of a method named default are not read as an element
features: [jsx]
---*/

const createElement = (tag: string) => tag;

class Loader {
  default<T>(value: T): T {
    return value;
  }
}

test("a method named default with type parameters", () => {
  expect(new Loader().default<string>("a")).toBe("a");
  expect(<b />).toBe("b");
});
