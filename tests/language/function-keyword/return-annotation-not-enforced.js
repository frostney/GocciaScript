/*---
description: Without strict types a function declaration or expression may return a value its return type does not allow
features: [types-as-comments, compat-function]
---*/

function declared(): number { return "s"; }

describe("return types without strict types", () => {
  test("a declaration and an expression", () => {
    const expression = function (): object { return 1; };
    expect(declared() + 1).toBe("s1");
    expect(expression() + 1).toBe(2);
  });

  test("a function called with new", () => {
    function Made(): number { this.x = 1; }
    expect(new Made().x).toBe(1);
  });
});
