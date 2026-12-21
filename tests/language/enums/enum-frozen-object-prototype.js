/*---
description: An enum declares its members while Object.prototype is frozen (this file freezes it for its whole run)
features: [enum-declaration]
---*/

Object.freeze(Object.prototype);

test("a member named like a method of a frozen Object.prototype is a member", () => {
  enum E { toString = 1, B = 2 }

  expect([...E]).toEqual([["toString", 1], ["B", 2]]);
  expect(E.toString).toBe(1);
});

test("a member with a new name is a member while Object.prototype is frozen", () => {
  enum E { enumMemberName = 1, B = 2 }

  expect([...E]).toEqual([["enumMemberName", 1], ["B", 2]]);
});
