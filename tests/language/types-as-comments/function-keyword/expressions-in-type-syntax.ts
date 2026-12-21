/*---
description: Function declarations accept computed keys and defaults with relational, shift, and division operators inside parameter, return, and type-parameter annotations
features: [types-as-comments, compat-function]
---*/

describe("function declarations with expressions inside type syntax", () => {
  const a = 4;
  const b = 2;

  test("function declaration parameter type with less-than in computed key", () => {
    function run(first: ({ [a < b]: z }) => number) {
      return 5;
    }

    expect(run((() => 0) as any)).toBe(5);
  });

  test("function declaration parameter type with division in default", () => {
    function run(second: (x = a / b) => number) {
      return 5;
    }

    expect(run((() => 0) as any)).toBe(5);
  });

  test("function declaration return type with left shift in computed key", () => {
    function run(): ({ [a << b]: z }) => number {
      return 5 as any;
    }

    expect(run()).toBe(5);
  });

  test("function declaration type parameter default with less-than in computed key", () => {
    function run<T = ({ [a < b]: z }) => number>(value: T) {
      return 5;
    }

    expect(run(1 as any)).toBe(5);
  });

  test("function declaration type parameter constraint with division in default", () => {
    function run<T extends (x = a / b) => number>(value: T) {
      return 5;
    }

    expect(run(1 as any)).toBe(5);
  });

  test("function overload parameter with conditional first-branch arrow returning Array of function type", () => {
    const c = 1;
    const d = 0;
    function run(h: (p = a ? (b): Array<() => void> => d : c) => void): number;
    function run(_h: any) {
      return 6;
    }

    expect(run(() => {})).toBe(6);
  });

  test("function overload parameter with unparenthesized function return type in default", () => {
    function run(h: (x = (): () => void => 1) => void): number;
    function run(_h: any) {
      return 7;
    }

    expect(run(() => {})).toBe(7);
  });
});
