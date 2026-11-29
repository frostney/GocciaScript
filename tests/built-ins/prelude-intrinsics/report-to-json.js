/*---
description: The test runner makes its report as JSON without reading a toJSON a test file put on Object.prototype or Array.prototype
features: [Goccia]
---*/

// left in place for the whole file: the runner's report is made after the last test
const refuse = () => { throw new Error("the report read toJSON"); };
Object.defineProperty(Object.prototype, "toJSON", { get: refuse, configurable: true });
Object.defineProperty(Array.prototype, "toJSON", { get: refuse, configurable: true });

test("a test file that adds toJSON getters still reports", () => {
  expect(1).toBe(1);
});
