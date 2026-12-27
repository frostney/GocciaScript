/*---
description: with a .only in the file, the innermost .only of each suite runs, a describe.only's other tests included only when nothing inside it is .only, and a .only inside a todo or skipped suite does not run, as Vitest 4.1.10's interpretTaskModes decides
features: [Goccia]
---*/

const ran = [];

afterAll(() => {
  expect(ran).toEqual(["inner only", "nested only", "whole suite"]);
});

describe.only("focused suite", () => {
  test("plain", () => ran.push("plain"));
  test.only("inner only", () => ran.push("inner only"));
  describe("nested", () => {
    test("nested plain", () => ran.push("nested plain"));
    test.only("nested only", () => ran.push("nested only"));
  });
});

describe.only("focused suite without an inner only", () => {
  test("whole suite", () => ran.push("whole suite"));
});

describe.todo("todo suite", () => {
  test.only("only in a todo suite", () => ran.push("only in a todo suite"));
});

describe.skip("skipped suite", () => {
  describe.only("only in a skipped suite", () => {
    test("inside", () => ran.push("only suite in a skipped suite"));
  });
});

test("outside", () => ran.push("outside"));
