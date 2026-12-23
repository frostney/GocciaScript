/*---
description: A with statement in a finally block leaves the with statement of the try block in force after an abrupt exit
features: [with, compat-non-strict-mode, try-catch-finally, for-of]
---*/

describe("with in a finally block", () => {
  test("names after a break in the try block's with keep their object", () => {
    const seen = [];
    const inTry = { name: "try" };
    const inFinally = { name: "finally" };
    for (const second of [false, true]) {
      try {
        with (inTry) {
          if (second) break;
          seen.push(name);
        }
      } finally {
        with (inFinally) {
          seen.push(name);
        }
      }
    }

    expect(seen).toEqual(["try", "finally", "finally"]);
  });
});
