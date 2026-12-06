/*---
description: Regular expression literal as the body of a do...while loop inside an arrow parameter default
features: [compat-while-loops, arrow-function, default-parameters, regexp]
---*/

describe("regular expression after do in an arrow parameter default", () => {
  test("do followed by a regular expression literal inside an arrow default body", () => {
    const f = (a = () => {
      do /[)]/;
      while (false);
      return 3;
    }) => a();

    expect(f()).toBe(3);
  });
});
