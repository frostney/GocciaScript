/*---
description: The timers a test's afterEach and onTestFinished hooks and a nested suite's afterAll leave run before the next test starts
features: [Timers]
---*/

describe("timers that hooks leave", () => {
  const ran = [];

  describe("a suite with hooks", () => {
    afterEach(() => { setTimeout(() => ran.push("afterEach"), 5); });
    afterAll(() => { setTimeout(() => ran.push("afterAll"), 5); });

    test("leaves one in onTestFinished", () => {
      onTestFinished(() => { setTimeout(() => ran.push("onTestFinished"), 1); });
      expect(ran).toEqual([]);
    });

    test("finds both run", () => {
      expect(ran).toEqual(["onTestFinished", "afterEach"]);
    });
  });

  test("a suite's afterAll leaves one that has run too", () => {
    expect(ran).toEqual(["onTestFinished", "afterEach", "afterEach", "afterAll"]);
  });
});
