/*---
description: An enum declares its members while Object.prototype is sealed (this file seals it for its whole run)
features: [enum-declaration]
---*/

Object.seal(Object.prototype);

test("a member named like a method of a sealed Object.prototype is a member", () => {
  enum E { toString = 1, B = 2 }

  expect([...E]).toEqual([["toString", 1], ["B", 2]]);
  expect(E.toString).toBe(1);
});

test("a member with a new name is a member while Object.prototype is sealed", () => {
  enum E { enumMemberName = 1, B = 2 }

  expect([...E]).toEqual([["enumMemberName", 1], ["B", 2]]);
});
