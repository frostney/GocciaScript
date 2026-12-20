/*---
description: for...in over a DOMException enumerates the prototype's name, message and code, then the legacy constants
features: [DOMException]
---*/

test("for...in visits name, message and code once, from the prototype", () => {
  const e = new DOMException("m", "AbortError");
  const keys = [];
  for (const key in e) {
    keys.push(key);
  }
  expect(keys.slice(0, 3)).toEqual(["name", "message", "code"]);
  expect(keys.length).toBe(3 + 25);
  expect(keys.filter((key) => Object.hasOwn(e, key))).toEqual([]);
});
