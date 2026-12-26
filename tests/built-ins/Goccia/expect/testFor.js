/*---
description: test.for and describe.for pass each case whole, and a test its context, as in Vitest 4.1.10
features: [test.for, describe.for]
---*/

const got = [];

describe("test.for", () => {
  test.for([
    [1, 2],
    [3, 4],
  ])("array case %i + %i", (pair) => {
    got.push(["array", pair]);
  });

  test.for([5, "x"])("item %s", (item) => {
    got.push(["item", item]);
  });

  test.for([[1, 2], 3])("mixed %s", (item) => {
    got.push(["mixed", item]);
  });

  test.for`
    a    | b
    ${1} | ${2}
    ${3} | ${4}
  `("tagged $a and $b", (row) => {
    got.push(["tagged", row]);
  });

  test.for([1])("gets the test's context second", (item, context) => {
    got.push(["context", typeof context.expect, typeof context.onTestFinished]);
    context.expect(item).toBe(1);
    context.onTestFinished(() => got.push(["finished"]));
  });

  test.skip.for([1, 2])("skipped %i", () => {
    throw new Error("a skipped case ran");
  });

  test.todo.for([1, 2])("todo %i");

  test("ran each case with its item", () => {
    expect(got).toEqual([
      ["array", [1, 2]],
      ["array", [3, 4]],
      ["item", 5],
      ["item", "x"],
      ["mixed", [1, 2]],
      ["mixed", 3],
      ["tagged", { a: 1, b: 2 }],
      ["tagged", { a: 3, b: 4 }],
      ["context", "function", "function"],
      ["finished"],
    ]);
  });
});

const suites = [];

describe.for([
  [1, 2],
  [3, 4],
])("suite %i, %i", (...args) => {
  suites.push(args);
  test("has a test", () => {
    expect(args.length).toBe(1);
  });
});

describe.for`
  name
  ${"x"}
`("tagged suite $name", (row) => {
  suites.push(["tagged", row]);
});

describe("describe.for", () => {
  test("called each suite with its case alone", () => {
    expect(suites).toEqual([[[1, 2]], [[3, 4]], ["tagged", { name: "x" }]]);
  });
});
