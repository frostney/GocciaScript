/*---
description: test.only.for and describe.only.for run only their cases in the file, beside a plain test.only; Vitest 4.1.10 ignores describe.only.for's modifier and this library honors it, so this file fails there
features: [test.for, describe.for]
---*/

const ran = [];

test.only.for([1, 2])("only case %i", (n) => {
  ran.push(`test ${n}`);
});

describe.only.for(["a"])("only suite %s", (name) => {
  test("runs", () => {
    ran.push(`suite ${name}`);
    expect(ran).toEqual(["test 1", "test 2", "suite a"]);
  });
});

test("a test outside them is skipped", () => {
  throw new Error("a test outside only ran");
});

describe("a suite outside them", () => {
  test("is skipped", () => {
    throw new Error("a suite outside only ran");
  });
});

test.only("ran both, beside a plain test.only", () => {
  expect(ran).toEqual(["test 1", "test 2", "suite a"]);
});
