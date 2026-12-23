/*---
description: The type parameters of a method named default are not read as an element
features: [jsx, dynamic-import]
---*/

test("a method named default with type parameters", () => {
  class Loader {
    default<T>(value: T): T {
      return value;
    }
  }
  expect(new Loader().default<string>("a")).toBe("a");
});

test("a method named default with type parameters on the line after a member named export", async () => {
  const { names } = await import("./helpers/member-named-export.tsx");
  expect(names.default("a")).toBe("a");
});
