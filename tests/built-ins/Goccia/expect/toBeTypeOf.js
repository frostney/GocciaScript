/*---
description: toBeTypeOf compares the typeof of the received value with the type it is given, as in Vitest 4.1.10
features: [toBeTypeOf]
---*/

const thrown = (fn) => {
  try {
    fn();
  } catch (e) {
    return e;
  }
  return null;
};

describe("toBeTypeOf", () => {
  test.each([
    ["number", 1],
    ["string", "a"],
    ["boolean", false],
    ["undefined", undefined],
    ["object", null],
    ["object", { a: 1 }],
    ["function", () => {}],
    ["bigint", 1n],
    ["symbol", Symbol("s")],
  ])("a value of type %s", (type, value) => {
    expect(value).toBeTypeOf(type);
    expect(value).not.toBeTypeOf(type === "string" ? "number" : "string");
  });

  test("an array, a class instance and a boxed string are objects", () => {
    expect([]).toBeTypeOf("object");
    expect(new Map()).toBeTypeOf("object");
    expect(new String("a")).toBeTypeOf("object");
    expect(class {}).toBeTypeOf("function");
  });

  test("a mismatch fails with an assertion error", () => {
    const e = thrown(() => expect(1).toBeTypeOf("string"));
    expect(e === null ? null : e.name).toBe("AssertionError");
  });

  test("a negated match fails", () => {
    const e = thrown(() => expect("a").not.toBeTypeOf("string"));
    expect(e === null ? null : e.name).toBe("AssertionError");
  });

  test("an unknown type matches nothing", () => {
    expect(1).not.toBeTypeOf("integer");
    expect(null).not.toBeTypeOf("null");
  });
});
