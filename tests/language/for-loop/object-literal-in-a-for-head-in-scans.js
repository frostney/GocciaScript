/*---
description: A { after a semicolon in a for head opens an object literal in a scan ahead of the parse, so a / after it divides
features: [compat-traditional-for-loop, arrow-function, default-parameters]
---*/

test("an object literal and a division in a for head's condition and update", () => {
  const f = (a = () => {
    let n = 0;
    for (let i = 0; {} / 2, i < 3; {} / 2, i++) n++;
    return n;
  }) => a;

  expect(f()()).toBe(3);
});
