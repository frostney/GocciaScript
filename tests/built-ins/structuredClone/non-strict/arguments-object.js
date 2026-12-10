/*---
description: structuredClone throws DataCloneError for every arguments object
features: [structuredClone]
---*/

// An arguments object has a [[ParameterMap]] internal slot, whether or not it
// maps parameters (ECMA-262 CreateMappedArgumentsObject and
// CreateUnmappedArgumentsObject), and StructuredSerializeInternal throws for a
// value with an internal slot it has no branch for. A write to the object does
// not remove the slot.
const expectDataCloneError = (make) => {
  expect(() => structuredClone(make())).toThrow(DOMException);
  expect(() => structuredClone(make())).toThrow(expect.objectContaining({ name: "DataCloneError", code: 25 }));
};

describe("structuredClone of an arguments object", () => {
  test("of a non-strict function with parameters throws DataCloneError", () => {
    function f(a, b) { return arguments; }
    expectDataCloneError(() => f(1, 2));
  });

  test("of a non-strict function without parameters throws DataCloneError", () => {
    function f() { return arguments; }
    expectDataCloneError(() => f(1, 2));
  });

  test("of a strict function throws DataCloneError", () => {
    function f(a, b) { "use strict"; return arguments; }
    expectDataCloneError(() => f(1, 2));
  });

  test("after a write to a new index throws DataCloneError", () => {
    function strict(a, b) { "use strict"; arguments[5] = 9; return arguments; }
    function nonStrict() { arguments[5] = 9; return arguments; }
    expectDataCloneError(() => strict(1, 2));
    expectDataCloneError(() => nonStrict(1, 2));
  });

  test("after a write to length throws DataCloneError", () => {
    function f(a, b) { "use strict"; arguments.length = 1; return arguments; }
    expectDataCloneError(() => f(1, 2));
  });

  test("after an index was deleted throws DataCloneError", () => {
    function f(a, b) { "use strict"; delete arguments[0]; return arguments; }
    expectDataCloneError(() => f(1, 2));
  });

  test("is refused without reading its Symbol.toStringTag", () => {
    function f(a) { return arguments; }
    const value = f(1);
    let reads = 0;
    Object.defineProperty(value, Symbol.toStringTag, {
      get() {
        reads++;
        throw new Error("the getter ran");
      },
    });
    expectDataCloneError(() => value);
    expect(reads).toBe(0);
    expect(() => structuredClone(value)).toThrow(expect.objectContaining({ message: "Arguments object could not be cloned." }));
  });
});
