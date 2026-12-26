/*---
description: describe.skip.for and describe.todo.for register their cases skipped or todo; Vitest 4.1.10 ignores the modifier of describe.for and this library honors it, as test.skip.for and test.todo.for do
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
});

describe("describe.for with a modifier", () => {
  test("still collects a skipped suite's tests, and never calls a todo suite's function", () => {
    expect(called).toEqual(["skip 1", "skip 2"]);
  });
});
