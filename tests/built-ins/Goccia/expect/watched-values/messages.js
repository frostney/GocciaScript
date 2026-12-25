/*---
description: A failure message prints any value without calling its getters or a Proxy's traps (#2834)
features: [Goccia]
---*/

import { watchedValues } from "../../../console/helpers/watched-values.js";

// the matchers here compare without reading a property, so only the printing of their message could run the values'
// code; .toEqual() and instanceof read getters and traps by design
const fails = (f) => {
  try {
    f();
  } catch {
    return;
  }
  throw new Error("the assertion passed");
};

test("a failure message runs no getter, setter or Proxy trap of the values it prints", () => {
  const { values, ran } = watchedValues();
  for (const v of values) {
    fails(() => expect(v).toBe(1));
    fails(() => expect(1).toBe(v));
    fails(() => expect(v).toBeNull());
    fails(() => expect(v).toBeUndefined());
    fails(() => expect(v).not.toBe(v));
  }
  fails(() => expect(values).toBe(1));
  expect(ran).toEqual([]);
});
