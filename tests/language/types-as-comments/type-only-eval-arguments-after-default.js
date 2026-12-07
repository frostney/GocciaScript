/*---
description: a type-only import specifier after a default import may be named eval or arguments, because it binds no variable
features: [types-as-comments]
---*/

// type-default-export.js exports only `default`, so both specifiers link only
// because they are type-only and erased
import fallback, { type arguments, type default as eval } from "./helpers/type-default-export.js";

test("type-only specifiers named arguments and eval are erased after a default import", () => {
  expect(fallback).toBe("the default");
});
