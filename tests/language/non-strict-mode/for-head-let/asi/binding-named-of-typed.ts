/*---
description: In non-strict mode with automatic semicolon insertion a for head declares a let binding named of with a type annotation
features: [compat-non-strict-mode, compat-asi, compat-traditional-for-loop, types-as-comments]
---*/

test("let of with a type annotation declares the counter of a traditional loop", () => {
  const seen: number[] = [];

  for (let of: number = 0; of < 2; of++) seen.push(of);

  expect(seen).toEqual([0, 1]);
});

test("let of with a type annotation and no initializer starts a list of declarations", () => {
  const seen: number[] = [];

  for (let of: number, n: number = 1; n < 3; n++) {
    of = n * 2;
    seen.push(of);
  }

  expect(seen).toEqual([2, 4]);
});
