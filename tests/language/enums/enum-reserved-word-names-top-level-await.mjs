/*---
description: An enum member named await in a module that uses top-level await, where a reference to await is refused
features: [enum-declaration, modules, top-level-await]
---*/

const awaited = await Promise.resolve(7);

enum E {
  await = 1,
  B = await Promise.resolve(awaited),
  C = E.await + 1
}

test("await names a member in a module that uses top-level await", () => {
  expect(E.await).toBe(1);
});

test("a later initializer awaits there", () => {
  expect(E.B).toBe(7);
});

test("a later member reaches the member named await through the enum", () => {
  expect(E.C).toBe(2);
});
