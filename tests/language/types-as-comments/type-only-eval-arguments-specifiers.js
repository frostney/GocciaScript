/*---
description: a type-only import specifier may be named eval or arguments, as in TypeScript, because it binds no variable
features: [types-as-comments]
---*/

// type-value-export.js exports only `type`, so the first two specifiers link
// only because they are type-only and erased
import { type eval, type if as arguments, type as kind } from "./helpers/type-value-export.js";

test("type-only specifiers named eval and arguments are erased beside a value import", () => {
  expect(kind).toBe(7);
});
