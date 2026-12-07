/*---
description: Non-strict script code may bind eval and arguments where ECMAScript allows it
features: [compat-function, compat-non-strict-mode]
---*/

describe("eval and arguments bindings in non-strict mode", () => {
  test("const and let declarations may bind eval and arguments", () => {
    const eval = 1;
    let arguments = 2;

    expect(eval + arguments).toBe(3);
  });

  test("an array destructuring pattern may bind eval and arguments", () => {
    const [eval, ...arguments] = [10, 20, 30];

    expect(eval + arguments.length).toBe(12);
  });

  test("a renamed object destructuring property may bind eval and arguments", () => {
    const { a: eval, b: arguments } = { a: 1, b: 2 };

    expect(eval + arguments).toBe(3);
  });

  test("object destructuring shorthand and defaults may bind eval and arguments", () => {
    const { eval, arguments = 5 } = { eval: 4 };

    expect(eval + arguments).toBe(9);
  });

  test("function declarations and expressions may bind eval and arguments", () => {
    function eval(arguments) {
      return arguments + 1;
    }
    const fn = function arguments(eval) {
      return eval * 2;
    };

    expect(eval(6)).toBe(7);
    expect(fn(4)).toBe(8);
  });

  test("arrow functions may bind eval and arguments in all parameter forms", () => {
    const bare = eval => eval + 1;
    const rest = (...arguments) => arguments.length;
    const patterned = ([eval, { arguments }]) => eval + arguments;

    expect(bare(3)).toBe(4);
    expect(rest(1, 2, 3)).toBe(3);
    expect(patterned([10, { arguments: 5 }])).toBe(15);
  });

  test("object methods and setters may bind eval and arguments", () => {
    let saved = 0;
    const obj = {
      method(eval) {
        return eval + 1;
      },
      set value(arguments) {
        saved = arguments;
      },
    };
    obj.value = 14;

    expect(obj.method(5)).toBe(6);
    expect(saved).toBe(14);
  });

  test("catch clauses and for-of heads may bind eval and arguments", () => {
    let caught = 0;
    try {
      throw [7, 8];
    } catch ([eval, ...arguments]) {
      caught = eval + arguments[0];
    }
    let sum = 0;
    for (const eval of [1, 2, 3]) {
      sum += eval;
    }

    expect(caught).toBe(15);
    expect(sum).toBe(6);
  });

  test("parenthesized, array, and shorthand object expressions read eval as a value", () => {
    const eval = 42;
    const grouped = (eval);
    const arrayed = [eval];
    const boxed = ({ eval });

    expect(grouped).toBe(42);
    expect(arrayed[0]).toBe(42);
    expect(boxed.eval).toBe(42);
  });
});
