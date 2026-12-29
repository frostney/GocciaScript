/*---
description: A generator method named function keeps its yield an operator in a scan ahead of the parse
features: [generators, arrow-function, default-parameters, regexp]
---*/

test("a generator method named function in a parameter default", () => {
  const f = (p = { *function() { yield {} / 2; yield /[)}]/.source; } }) => p;

  expect([...f().function()]).toEqual([NaN, "[)}]"]);
});
