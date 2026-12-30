/*---
description: After the in of a for (var x = init in obj) head an expression follows, so a / after its comma's operand divides in a scan ahead of the parse
features: [compat-for-in-loop, compat-var, compat-non-strict-mode, arrow-function, default-parameters]
---*/

test("a comma expression with a division as the object of a var initializer head", () => {
  const q = 8;
  const f = (a = () => {
    for (var k = 6 in 0, q / 2) {}
    return k;
  }) => a;

  expect(f()()).toBe(6);
});
