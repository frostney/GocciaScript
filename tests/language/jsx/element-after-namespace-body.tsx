/*---
description: An element on the same line after the `}` that ends the body of a namespace, a module, an enum or `declare global` starts a statement, as TypeScript reads it, also when the namespace's name has dots or the module's is a string
features: [jsx, types-as-comments]
---*/

const made: unknown[] = [];
const createElement = (tag: unknown) => {
  made.push(tag);
  return tag;
};

// prettier-ignore
namespace N.M { export const k = 1; } <a />;
// prettier-ignore
enum E { A } <b />;
// prettier-ignore
declare module "x" {} <c />;
// prettier-ignore
declare global {} <d />;
// prettier-ignore
namespace P { export const k = 2; } <e />;

test("an element after each body", () => {
  expect(made).toEqual(["a", "b", "c", "d", "e"]);
  expect(N.M.k + P.k + E.A).toBe(3);
});
