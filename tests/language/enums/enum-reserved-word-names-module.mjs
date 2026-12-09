/*---
description: An enum member named await at a module's top level, where await is reserved
features: [enum-declaration, modules]
---*/

enum E {
  await = 1,
  B = E.await + 1
}

test("a member named await at a module's top level", () => {
  expect(E.await).toBe(1);
});

test("a later member reaches it through the enum", () => {
  expect(E.B).toBe(2);
});
