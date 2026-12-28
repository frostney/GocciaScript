/*---
description: describe.skip.for and describe.todo.for register their cases skipped or todo, calling the function of each to collect its tests; Vitest 4.1.10 ignores the modifier of describe.for and this library honors it, as test.skip.for and test.todo.for do
features: [describe.for]
---*/

const called = [];

describe.skip.for([1, 2])("skipped suite %i", (n) => {
  called.push(`skip ${n}`);
  test("is skipped", () => {
    throw new Error("a test in a skipped suite ran");
  });
});

describe.todo.for([1, 2])("todo suite %i", (n) => {
  called.push(`todo ${n}`);
  test("is todo", () => {
    throw new Error("a test in a todo suite ran");
  });
});

describe("describe.for with a modifier", () => {
  test("still collects a skipped or todo suite's tests", () => {
    expect(called).toEqual(["skip 1", "skip 2", "todo 1", "todo 2"]);
  });
});
