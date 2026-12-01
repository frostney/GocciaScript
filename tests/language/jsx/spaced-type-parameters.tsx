/*---
description: In .tsx, a type parameter list written with a space after its < stays type syntax, since only a comment after < opens an element
features: [jsx]
---*/

test("a spaced generic function type in an annotation", () => {
  const identity: < T>(x: T) => T = (x) => x;
  expect(identity(3)).toBe(3);
});
