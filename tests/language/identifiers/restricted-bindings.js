/*---
description: Non-binding uses of eval and arguments remain valid in strict mode
features: [identifiers]
---*/

describe("non-binding uses of eval and arguments in strict mode", () => {
  test("property keys and member access may be named eval and arguments", () => {
    const obj = { eval: 1, arguments: 2 };

    expect(obj.eval).toBe(1);
    expect(obj.arguments).toBe(2);
  });

  test("object methods and accessors may be named eval and arguments", () => {
    let stored = 0;
    const obj = {
      eval() {
        return 10;
      },
      get arguments() {
        return stored;
      },
      set arguments(value) {
        stored = value;
      },
    };
    obj.arguments = 20;

    expect(obj.eval()).toBe(10);
    expect(obj.arguments).toBe(20);
  });

  test("class members and private fields may be named eval and arguments", () => {
    class Box {
      static arguments = 3;
      #eval = 4;

      eval() {
        return this.#eval;
      }
    }

    expect(Box.arguments).toBe(3);
    expect(new Box().eval()).toBe(4);
  });

  test("destructuring property keys may be named eval and arguments", () => {
    const { eval: first, arguments: second } = { eval: 5, arguments: 6 };

    expect(first).toBe(5);
    expect(second).toBe(6);
  });

  test("typeof eval evaluates cleanly in strict mode", () => {
    const direct = typeof eval;
    const parenthesized = (typeof eval);
    const inArray = [typeof eval];

    expect(direct).toBe("undefined");
    expect(parenthesized).toBe("undefined");
    expect(inArray[0]).toBe("undefined");
  });

  test("enum members may be named eval and arguments", () => {
    enum Names {
      eval = 1,
      arguments = 2,
    }

    expect(Names.eval).toBe(1);
    expect(Names.arguments).toBe(2);
  });
});
