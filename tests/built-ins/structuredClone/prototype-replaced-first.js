/*---
description: structuredClone refuses the prototypes the host's install found, even when a script replaced a prelude function's prototype before the first clone
features: [structuredClone]
---*/

// before any clone: the set of refused prototypes is made at the first one (ADR 0269), from what the install read
const originalAtobPrototype = atob.prototype;
const replacement = { replaced: true };
structuredClone.prototype = replacement;
atob.prototype = { other: true };

test("an object from a prototype a script put on a prelude function clones", () => {
  expect(structuredClone(Object.create(replacement))).toEqual({});
});

test("an object from the prototype the install found is refused", () => {
  let error;
  try {
    structuredClone(Object.create(originalAtobPrototype));
  } catch (e) {
    error = e;
  }
  expect(error instanceof DOMException).toBe(true);
  expect(error.name).toBe("DataCloneError");
});
