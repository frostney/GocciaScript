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
    const f = () => 5;
    function run(): ({ [a << b]: z }) => number {
      return f;
    }

    expect(run()).toBe(f);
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

// A function expression's `void` return type is the type, which is complete:
// the '{' after `function (): void` opens the function's body, not the
// operand of a `void` operator (#3542). `void` as an operator keeps its
// operand.
describe("void and other complete return types of a function expression inside type syntax", () => {
  const a = 4;
  const y: unknown = 0;

  test("in a function type's parameter default", () => {
    let f: (x = function (): void {}) => void = () => {};
    let g: (x = function (): void { String(1); }, z = 1) => void = () => {};

    expect(typeof f).toBe("function");
    expect(typeof g).toBe("function");
  });

  test("in a constructor type's parameter default", () => {
    let f: new (x = function (): void {}) => void = class {};

    expect(typeof f).toBe("function");
  });

  test("in a destructuring default of a function type's parameter", () => {
    let f: ({ p = function (): void {} }) => void = () => {};
    let g: ([q = function (): void {}]) => void = () => {};

    expect(typeof f).toBe("function");
    expect(typeof g).toBe("function");
  });

  test("in an object type's computed key", () => {
    let f: { [function (): void {}.name]: number } = {} as any;
    let g: { [(function (): void {}).name]: number } = {} as any;

    expect(f).toEqual({});
    expect(g).toEqual({});
  });

  test("in a type alias, an interface member, a parameter's and a return type", () => {
    type F = (x?: number, z = function (): void {}) => void;
    interface I { m(x = function (): void {}): void }
    function run(h: (x = function (): void {}) => void): (x = function (): void {}) => number {
      return (() => 3) as any;
    }

    expect(run(() => {})()).toBe(3);
  });

  test("in a class field's type", () => {
    class C {
      f: (x = function (): void {}) => void = () => {};
    }

    expect(typeof new C().f).toBe("function");
  });

  test("with a body, a member access, a call, a conditional or an operator after it", () => {
    let f: (x = function (): void {}.call) => void = () => {};
    let g: (x = function (): void {} ? 1 : 2) => void = () => {};
    let h: (x = function (): void {} + void 0) => void = () => {};
    let i: (x = function (): void
    {}) => void = () => {};

    expect([typeof f, typeof g, typeof h, typeof i]).toEqual(["function", "function", "function", "function"]);
  });

  test("void in a union, a function type or type arguments of the return type", () => {
    let f: (x = function (): number | void {}) => void = () => {};
    let g: (x = function (): () => void {}) => void = () => {};
    let h: (x = async function (): Promise<void> {}) => void = () => {};
    let i: (x = function* (): Generator<void> {}) => void = () => {};

    expect([typeof f, typeof g, typeof h, typeof i]).toEqual(["function", "function", "function", "function"]);
  });

  test("typeof, keyof, unique symbol and type predicates as the return type", () => {
    let f: (x = function (): typeof a {}) => void = () => {};
    let g: (x = function (): keyof { k: 1 } {}) => void = () => {};
    let h: (x = function (): unique symbol {}) => void = () => {};
    let i: (x = function (v): asserts v is number {}) => void = () => {};
    let j: (x = function (v): asserts v {}) => void = () => {};
    let k: (x = function (v): v is number {}) => void = () => {};

    expect([typeof f, typeof g, typeof h, typeof i, typeof j, typeof k]).toEqual(
      ["function", "function", "function", "function", "function", "function"]);
  });

  test("keyof, unique and readonly as names after typeof", () => {
    // `readonly` written with an escape is the keyword, which TypeScript's
    // parser refuses so (TS1260): scripts/test-cli-parser.ts has that row.
    let f: (x = function (): typeof readonly {}) => void = () => {};
    let g: (x = function (): typeof unique {}) => void = () => {};
    let h: (x = function (): typeof keyof {}) => void = () => {};

    expect([typeof f, typeof g, typeof h]).toEqual(["function", "function", "function"]);
  });

  test("void as an operator, an asserted type or a type argument keeps its reading", () => {
    let f: (x = void 0) => void = () => {};
    let g: (x = void function (): void {}) => void = () => {};
    let h: { [void 0]: number } = {} as any;
    let i: (x = y as void) => void = () => {};
    let j: (x = y satisfies void) => void = () => {};
    let k: (x = Array<void>()) => void = () => {};

    expect([typeof f, typeof g, typeof i, typeof j, typeof k]).toEqual(
      ["function", "function", "function", "function", "function"]);
    expect(h).toEqual({});
  });

  test("a function expression with a void return type outside type syntax", () => {
    const g = (x = function (): void {}) => typeof x;
    const h = function (): void {};

    expect(g()).toBe("function");
    expect(typeof h).toBe("function");
  });
});
