/*---
description: describe.only.each runs only its suites in the file, beside test.only.each, as in Vitest 4.1.10
features: [test.each, describe.each]
---*/

const ran = [];

test.only.each([[1], 2])("only test %s", (row) => {
  ran.push(["test", row]);
});

describe.only.each([["a", 1]])("only suite %s", (...args) => {
  test("runs", () => {
    ran.push(["suite", args]);
  });
});

// outside the suite: a suite that lost its focus runs no test of its own
afterAll(() => {
  expect(ran).toEqual([
    ["test", [1]],
    ["test", 2],
    ["suite", ["a", 1]],
  ]);
});

test("a test outside them is skipped", () => {
  throw new Error("a test outside only ran");
});

describe("a suite outside them", () => {
  test("is skipped", () => {
    throw new Error("a suite outside only ran");
  });
});
