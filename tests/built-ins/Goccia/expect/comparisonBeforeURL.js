/*---
description: A comparison made before URL is first used looks up nothing a script put on Object.prototype
features: [Goccia]
---*/

// URL is built on its first use, so this file uses no URL: the check for one that Vitest's equals makes must not
// look the URL prototype up through Object.prototype until then
test("a comparison looks up nothing a script put on Object.prototype before URL is first used", () => {
  const ran = [];
  Object.defineProperty(Object.prototype, "urlPrototype", {
    configurable: true,
    get() {
      ran.push("urlPrototype");
      return undefined;
    },
  });
  try {
    expect({ a: 1 }).toEqual({ a: 1 });
  } finally {
    delete Object.prototype.urlPrototype;
  }
  expect(ran).toEqual([]);
});
