/*---
description: a test or suite registered once the tests run is refused, with Vitest 4.1.10's message inside a test or its beforeEach hook, so it never sits unrun in the registry (#3673)
features: [Goccia]
---*/

const IN_TEST = 'Calling the test function inside another test function is not allowed. Please put it inside "describe" or "suite" so it can be properly collected.';
const IN_SUITE = "Calling the suite function inside test function is not allowed. It can be only called at the top level or inside another suite function.";

describe("registration inside a test", () => {
  test("test is refused", () => {
    expect(() => test("late", () => {})).toThrow(new Error(IN_TEST));
    expect(() => test.skip("late", () => {})).toThrow(new Error(IN_TEST));
    expect(() => test.todo("late")).toThrow(new Error(IN_TEST));
    expect(() => test.each([1])("late %i", () => {})).toThrow(new Error(IN_TEST));
  });
  test("describe is refused", () => {
    expect(() => describe("late suite", () => {})).toThrow(new Error(IN_SUITE));
    expect(() => describe.todo("late todo")).toThrow(new Error(IN_SUITE));
  });
});

describe("registration in a beforeEach hook", () => {
  let thrown;
  beforeEach(() => {
    try { test("from the hook", () => {}); } catch (e) { thrown = e; }
  });
  test("is refused as inside the test", () => {
    expect(thrown.message).toBe(IN_TEST);
  });
});

describe("registration in beforeAll", () => {
  let thrown;
  beforeAll(() => {
    try { test("from beforeAll", () => {}); } catch (e) { thrown = e; }
  });
  test("is refused, naming the call", () => {
    expect(thrown.message).toBe("Calling the test function after the file's tests were collected is not allowed. It can be only called at the top level or inside a suite function.");
  });
});
