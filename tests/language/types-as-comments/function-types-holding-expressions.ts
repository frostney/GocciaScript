/*---
description: A function type is enforced whatever operator an expression in its parameters holds, in a computed key, a default or a nested function type
features: [types-as-comments, strict-type-enforcement]
---*/

// Each line holds one of the operators that hold a `<` or a `>`; the
// expressions are never evaluated.
const a = 1;
const b = 2;
let v = 4;
const fn = () => 0;

describe("a variable's function type refuses a primitive and accepts a function", () => {

  test("with a computed key", () => {
    expect(() => { const h: ({ [a < b]: z }) => number = null as any; }).toThrow(TypeError);
    { const h: ({ [a < b]: z }) => number = fn; expect(h).toBe(fn); }
    expect(() => { const h: ({ [a > b]: z }) => number = null as any; }).toThrow(TypeError);
    { const h: ({ [a > b]: z }) => number = fn; expect(h).toBe(fn); }
    expect(() => { const h: ({ [a <= b]: z }) => number = null as any; }).toThrow(TypeError);
    { const h: ({ [a <= b]: z }) => number = fn; expect(h).toBe(fn); }
    expect(() => { const h: ({ [a >= b]: z }) => number = null as any; }).toThrow(TypeError);
    { const h: ({ [a >= b]: z }) => number = fn; expect(h).toBe(fn); }
    expect(() => { const h: ({ [a << b]: z }) => number = null as any; }).toThrow(TypeError);
    { const h: ({ [a << b]: z }) => number = fn; expect(h).toBe(fn); }
    expect(() => { const h: ({ [a >> b]: z }) => number = null as any; }).toThrow(TypeError);
    { const h: ({ [a >> b]: z }) => number = fn; expect(h).toBe(fn); }
    expect(() => { const h: ({ [a >>> b]: z }) => number = null as any; }).toThrow(TypeError);
    { const h: ({ [a >>> b]: z }) => number = fn; expect(h).toBe(fn); }
    expect(() => { const h: ({ [v <<= b]: z }) => number = null as any; }).toThrow(TypeError);
    { const h: ({ [v <<= b]: z }) => number = fn; expect(h).toBe(fn); }
    expect(() => { const h: ({ [v >>= b]: z }) => number = null as any; }).toThrow(TypeError);
    { const h: ({ [v >>= b]: z }) => number = fn; expect(h).toBe(fn); }
    expect(() => { const h: ({ [v >>>= b]: z }) => number = null as any; }).toThrow(TypeError);
    { const h: ({ [v >>>= b]: z }) => number = fn; expect(h).toBe(fn); }
    expect(() => { const h: ({ [(() => a)()]: z }) => number = null as any; }).toThrow(TypeError);
    { const h: ({ [(() => a)()]: z }) => number = fn; expect(h).toBe(fn); }
  });

  test("with a computed key, beside type arguments", () => {
    expect(() => { const h: <T>(x: Array<T>, { [a < b]: z }: object) => Array<T> = null as any; }).toThrow(TypeError);
    { const h: <T>(x: Array<T>, { [a < b]: z }: object) => Array<T> = fn; expect(h).toBe(fn); }
    expect(() => { const h: <T>(x: Array<T>, { [a > b]: z }: object) => Array<T> = null as any; }).toThrow(TypeError);
    { const h: <T>(x: Array<T>, { [a > b]: z }: object) => Array<T> = fn; expect(h).toBe(fn); }
    expect(() => { const h: <T>(x: Array<T>, { [a <= b]: z }: object) => Array<T> = null as any; }).toThrow(TypeError);
    { const h: <T>(x: Array<T>, { [a <= b]: z }: object) => Array<T> = fn; expect(h).toBe(fn); }
    expect(() => { const h: <T>(x: Array<T>, { [a >= b]: z }: object) => Array<T> = null as any; }).toThrow(TypeError);
    { const h: <T>(x: Array<T>, { [a >= b]: z }: object) => Array<T> = fn; expect(h).toBe(fn); }
    expect(() => { const h: <T>(x: Array<T>, { [a << b]: z }: object) => Array<T> = null as any; }).toThrow(TypeError);
    { const h: <T>(x: Array<T>, { [a << b]: z }: object) => Array<T> = fn; expect(h).toBe(fn); }
    expect(() => { const h: <T>(x: Array<T>, { [a >> b]: z }: object) => Array<T> = null as any; }).toThrow(TypeError);
    { const h: <T>(x: Array<T>, { [a >> b]: z }: object) => Array<T> = fn; expect(h).toBe(fn); }
    expect(() => { const h: <T>(x: Array<T>, { [a >>> b]: z }: object) => Array<T> = null as any; }).toThrow(TypeError);
    { const h: <T>(x: Array<T>, { [a >>> b]: z }: object) => Array<T> = fn; expect(h).toBe(fn); }
    expect(() => { const h: <T>(x: Array<T>, { [v <<= b]: z }: object) => Array<T> = null as any; }).toThrow(TypeError);
    { const h: <T>(x: Array<T>, { [v <<= b]: z }: object) => Array<T> = fn; expect(h).toBe(fn); }
    expect(() => { const h: <T>(x: Array<T>, { [v >>= b]: z }: object) => Array<T> = null as any; }).toThrow(TypeError);
    { const h: <T>(x: Array<T>, { [v >>= b]: z }: object) => Array<T> = fn; expect(h).toBe(fn); }
    expect(() => { const h: <T>(x: Array<T>, { [v >>>= b]: z }: object) => Array<T> = null as any; }).toThrow(TypeError);
    { const h: <T>(x: Array<T>, { [v >>>= b]: z }: object) => Array<T> = fn; expect(h).toBe(fn); }
    expect(() => { const h: <T>(x: Array<T>, { [(() => a)()]: z }: object) => Array<T> = null as any; }).toThrow(TypeError);
    { const h: <T>(x: Array<T>, { [(() => a)()]: z }: object) => Array<T> = fn; expect(h).toBe(fn); }
  });

  test("with a computed key, beside unions", () => {
    expect(() => { const h: (x: number | string, { [a < b]: z }: object) => number | string = null as any; }).toThrow(TypeError);
    { const h: (x: number | string, { [a < b]: z }: object) => number | string = fn; expect(h).toBe(fn); }
    expect(() => { const h: (x: number | string, { [a > b]: z }: object) => number | string = null as any; }).toThrow(TypeError);
    { const h: (x: number | string, { [a > b]: z }: object) => number | string = fn; expect(h).toBe(fn); }
    expect(() => { const h: (x: number | string, { [a <= b]: z }: object) => number | string = null as any; }).toThrow(TypeError);
    { const h: (x: number | string, { [a <= b]: z }: object) => number | string = fn; expect(h).toBe(fn); }
    expect(() => { const h: (x: number | string, { [a >= b]: z }: object) => number | string = null as any; }).toThrow(TypeError);
    { const h: (x: number | string, { [a >= b]: z }: object) => number | string = fn; expect(h).toBe(fn); }
    expect(() => { const h: (x: number | string, { [a << b]: z }: object) => number | string = null as any; }).toThrow(TypeError);
    { const h: (x: number | string, { [a << b]: z }: object) => number | string = fn; expect(h).toBe(fn); }
    expect(() => { const h: (x: number | string, { [a >> b]: z }: object) => number | string = null as any; }).toThrow(TypeError);
    { const h: (x: number | string, { [a >> b]: z }: object) => number | string = fn; expect(h).toBe(fn); }
    expect(() => { const h: (x: number | string, { [a >>> b]: z }: object) => number | string = null as any; }).toThrow(TypeError);
    { const h: (x: number | string, { [a >>> b]: z }: object) => number | string = fn; expect(h).toBe(fn); }
    expect(() => { const h: (x: number | string, { [v <<= b]: z }: object) => number | string = null as any; }).toThrow(TypeError);
    { const h: (x: number | string, { [v <<= b]: z }: object) => number | string = fn; expect(h).toBe(fn); }
    expect(() => { const h: (x: number | string, { [v >>= b]: z }: object) => number | string = null as any; }).toThrow(TypeError);
    { const h: (x: number | string, { [v >>= b]: z }: object) => number | string = fn; expect(h).toBe(fn); }
    expect(() => { const h: (x: number | string, { [v >>>= b]: z }: object) => number | string = null as any; }).toThrow(TypeError);
    { const h: (x: number | string, { [v >>>= b]: z }: object) => number | string = fn; expect(h).toBe(fn); }
    expect(() => { const h: (x: number | string, { [(() => a)()]: z }: object) => number | string = null as any; }).toThrow(TypeError);
    { const h: (x: number | string, { [(() => a)()]: z }: object) => number | string = fn; expect(h).toBe(fn); }
  });

  test("with a default", () => {
    expect(() => { const h: (x = a < b) => number = null as any; }).toThrow(TypeError);
    { const h: (x = a < b) => number = fn; expect(h).toBe(fn); }
    expect(() => { const h: (x = a > b) => number = null as any; }).toThrow(TypeError);
    { const h: (x = a > b) => number = fn; expect(h).toBe(fn); }
    expect(() => { const h: (x = a <= b) => number = null as any; }).toThrow(TypeError);
    { const h: (x = a <= b) => number = fn; expect(h).toBe(fn); }
    expect(() => { const h: (x = a >= b) => number = null as any; }).toThrow(TypeError);
    { const h: (x = a >= b) => number = fn; expect(h).toBe(fn); }
    expect(() => { const h: (x = a << b) => number = null as any; }).toThrow(TypeError);
    { const h: (x = a << b) => number = fn; expect(h).toBe(fn); }
    expect(() => { const h: (x = a >> b) => number = null as any; }).toThrow(TypeError);
    { const h: (x = a >> b) => number = fn; expect(h).toBe(fn); }
    expect(() => { const h: (x = a >>> b) => number = null as any; }).toThrow(TypeError);
    { const h: (x = a >>> b) => number = fn; expect(h).toBe(fn); }
    expect(() => { const h: (x = v <<= b) => number = null as any; }).toThrow(TypeError);
    { const h: (x = v <<= b) => number = fn; expect(h).toBe(fn); }
    expect(() => { const h: (x = v >>= b) => number = null as any; }).toThrow(TypeError);
    { const h: (x = v >>= b) => number = fn; expect(h).toBe(fn); }
    expect(() => { const h: (x = v >>>= b) => number = null as any; }).toThrow(TypeError);
    { const h: (x = v >>>= b) => number = fn; expect(h).toBe(fn); }
    expect(() => { const h: (x = (() => a)()) => number = null as any; }).toThrow(TypeError);
    { const h: (x = (() => a)()) => number = fn; expect(h).toBe(fn); }
  });

  test("with a default, beside type arguments", () => {
    expect(() => { const h: <T>(x: Array<T>, y = a < b) => Array<T> = null as any; }).toThrow(TypeError);
    { const h: <T>(x: Array<T>, y = a < b) => Array<T> = fn; expect(h).toBe(fn); }
    expect(() => { const h: <T>(x: Array<T>, y = a > b) => Array<T> = null as any; }).toThrow(TypeError);
    { const h: <T>(x: Array<T>, y = a > b) => Array<T> = fn; expect(h).toBe(fn); }
    expect(() => { const h: <T>(x: Array<T>, y = a <= b) => Array<T> = null as any; }).toThrow(TypeError);
    { const h: <T>(x: Array<T>, y = a <= b) => Array<T> = fn; expect(h).toBe(fn); }
    expect(() => { const h: <T>(x: Array<T>, y = a >= b) => Array<T> = null as any; }).toThrow(TypeError);
    { const h: <T>(x: Array<T>, y = a >= b) => Array<T> = fn; expect(h).toBe(fn); }
    expect(() => { const h: <T>(x: Array<T>, y = a << b) => Array<T> = null as any; }).toThrow(TypeError);
    { const h: <T>(x: Array<T>, y = a << b) => Array<T> = fn; expect(h).toBe(fn); }
    expect(() => { const h: <T>(x: Array<T>, y = a >> b) => Array<T> = null as any; }).toThrow(TypeError);
    { const h: <T>(x: Array<T>, y = a >> b) => Array<T> = fn; expect(h).toBe(fn); }
    expect(() => { const h: <T>(x: Array<T>, y = a >>> b) => Array<T> = null as any; }).toThrow(TypeError);
    { const h: <T>(x: Array<T>, y = a >>> b) => Array<T> = fn; expect(h).toBe(fn); }
    expect(() => { const h: <T>(x: Array<T>, y = v <<= b) => Array<T> = null as any; }).toThrow(TypeError);
    { const h: <T>(x: Array<T>, y = v <<= b) => Array<T> = fn; expect(h).toBe(fn); }
    expect(() => { const h: <T>(x: Array<T>, y = v >>= b) => Array<T> = null as any; }).toThrow(TypeError);
    { const h: <T>(x: Array<T>, y = v >>= b) => Array<T> = fn; expect(h).toBe(fn); }
    expect(() => { const h: <T>(x: Array<T>, y = v >>>= b) => Array<T> = null as any; }).toThrow(TypeError);
    { const h: <T>(x: Array<T>, y = v >>>= b) => Array<T> = fn; expect(h).toBe(fn); }
    expect(() => { const h: <T>(x: Array<T>, y = (() => a)()) => Array<T> = null as any; }).toThrow(TypeError);
    { const h: <T>(x: Array<T>, y = (() => a)()) => Array<T> = fn; expect(h).toBe(fn); }
  });

  test("with a default, beside unions", () => {
    expect(() => { const h: (x: number | string, y = a < b) => number | string = null as any; }).toThrow(TypeError);
    { const h: (x: number | string, y = a < b) => number | string = fn; expect(h).toBe(fn); }
    expect(() => { const h: (x: number | string, y = a > b) => number | string = null as any; }).toThrow(TypeError);
    { const h: (x: number | string, y = a > b) => number | string = fn; expect(h).toBe(fn); }
    expect(() => { const h: (x: number | string, y = a <= b) => number | string = null as any; }).toThrow(TypeError);
    { const h: (x: number | string, y = a <= b) => number | string = fn; expect(h).toBe(fn); }
    expect(() => { const h: (x: number | string, y = a >= b) => number | string = null as any; }).toThrow(TypeError);
    { const h: (x: number | string, y = a >= b) => number | string = fn; expect(h).toBe(fn); }
    expect(() => { const h: (x: number | string, y = a << b) => number | string = null as any; }).toThrow(TypeError);
    { const h: (x: number | string, y = a << b) => number | string = fn; expect(h).toBe(fn); }
    expect(() => { const h: (x: number | string, y = a >> b) => number | string = null as any; }).toThrow(TypeError);
    { const h: (x: number | string, y = a >> b) => number | string = fn; expect(h).toBe(fn); }
    expect(() => { const h: (x: number | string, y = a >>> b) => number | string = null as any; }).toThrow(TypeError);
    { const h: (x: number | string, y = a >>> b) => number | string = fn; expect(h).toBe(fn); }
    expect(() => { const h: (x: number | string, y = v <<= b) => number | string = null as any; }).toThrow(TypeError);
    { const h: (x: number | string, y = v <<= b) => number | string = fn; expect(h).toBe(fn); }
    expect(() => { const h: (x: number | string, y = v >>= b) => number | string = null as any; }).toThrow(TypeError);
    { const h: (x: number | string, y = v >>= b) => number | string = fn; expect(h).toBe(fn); }
    expect(() => { const h: (x: number | string, y = v >>>= b) => number | string = null as any; }).toThrow(TypeError);
    { const h: (x: number | string, y = v >>>= b) => number | string = fn; expect(h).toBe(fn); }
    expect(() => { const h: (x: number | string, y = (() => a)()) => number | string = null as any; }).toThrow(TypeError);
    { const h: (x: number | string, y = (() => a)()) => number | string = fn; expect(h).toBe(fn); }
  });

  test("with a nested function type", () => {
    expect(() => { const h: (f: (x = a < b) => number) => number = null as any; }).toThrow(TypeError);
    { const h: (f: (x = a < b) => number) => number = fn; expect(h).toBe(fn); }
    expect(() => { const h: (f: (x = a > b) => number) => number = null as any; }).toThrow(TypeError);
    { const h: (f: (x = a > b) => number) => number = fn; expect(h).toBe(fn); }
    expect(() => { const h: (f: (x = a <= b) => number) => number = null as any; }).toThrow(TypeError);
    { const h: (f: (x = a <= b) => number) => number = fn; expect(h).toBe(fn); }
    expect(() => { const h: (f: (x = a >= b) => number) => number = null as any; }).toThrow(TypeError);
    { const h: (f: (x = a >= b) => number) => number = fn; expect(h).toBe(fn); }
    expect(() => { const h: (f: (x = a << b) => number) => number = null as any; }).toThrow(TypeError);
    { const h: (f: (x = a << b) => number) => number = fn; expect(h).toBe(fn); }
    expect(() => { const h: (f: (x = a >> b) => number) => number = null as any; }).toThrow(TypeError);
    { const h: (f: (x = a >> b) => number) => number = fn; expect(h).toBe(fn); }
    expect(() => { const h: (f: (x = a >>> b) => number) => number = null as any; }).toThrow(TypeError);
    { const h: (f: (x = a >>> b) => number) => number = fn; expect(h).toBe(fn); }
    expect(() => { const h: (f: (x = v <<= b) => number) => number = null as any; }).toThrow(TypeError);
    { const h: (f: (x = v <<= b) => number) => number = fn; expect(h).toBe(fn); }
    expect(() => { const h: (f: (x = v >>= b) => number) => number = null as any; }).toThrow(TypeError);
    { const h: (f: (x = v >>= b) => number) => number = fn; expect(h).toBe(fn); }
    expect(() => { const h: (f: (x = v >>>= b) => number) => number = null as any; }).toThrow(TypeError);
    { const h: (f: (x = v >>>= b) => number) => number = fn; expect(h).toBe(fn); }
    expect(() => { const h: (f: (x = (() => a)()) => number) => number = null as any; }).toThrow(TypeError);
    { const h: (f: (x = (() => a)()) => number) => number = fn; expect(h).toBe(fn); }
  });

  test("with a nested function type, beside type arguments", () => {
    expect(() => { const h: <T>(x: Array<T>, f: (y = a < b) => number) => Array<T> = null as any; }).toThrow(TypeError);
    { const h: <T>(x: Array<T>, f: (y = a < b) => number) => Array<T> = fn; expect(h).toBe(fn); }
    expect(() => { const h: <T>(x: Array<T>, f: (y = a > b) => number) => Array<T> = null as any; }).toThrow(TypeError);
    { const h: <T>(x: Array<T>, f: (y = a > b) => number) => Array<T> = fn; expect(h).toBe(fn); }
    expect(() => { const h: <T>(x: Array<T>, f: (y = a <= b) => number) => Array<T> = null as any; }).toThrow(TypeError);
    { const h: <T>(x: Array<T>, f: (y = a <= b) => number) => Array<T> = fn; expect(h).toBe(fn); }
    expect(() => { const h: <T>(x: Array<T>, f: (y = a >= b) => number) => Array<T> = null as any; }).toThrow(TypeError);
    { const h: <T>(x: Array<T>, f: (y = a >= b) => number) => Array<T> = fn; expect(h).toBe(fn); }
    expect(() => { const h: <T>(x: Array<T>, f: (y = a << b) => number) => Array<T> = null as any; }).toThrow(TypeError);
    { const h: <T>(x: Array<T>, f: (y = a << b) => number) => Array<T> = fn; expect(h).toBe(fn); }
    expect(() => { const h: <T>(x: Array<T>, f: (y = a >> b) => number) => Array<T> = null as any; }).toThrow(TypeError);
    { const h: <T>(x: Array<T>, f: (y = a >> b) => number) => Array<T> = fn; expect(h).toBe(fn); }
    expect(() => { const h: <T>(x: Array<T>, f: (y = a >>> b) => number) => Array<T> = null as any; }).toThrow(TypeError);
    { const h: <T>(x: Array<T>, f: (y = a >>> b) => number) => Array<T> = fn; expect(h).toBe(fn); }
    expect(() => { const h: <T>(x: Array<T>, f: (y = v <<= b) => number) => Array<T> = null as any; }).toThrow(TypeError);
    { const h: <T>(x: Array<T>, f: (y = v <<= b) => number) => Array<T> = fn; expect(h).toBe(fn); }
    expect(() => { const h: <T>(x: Array<T>, f: (y = v >>= b) => number) => Array<T> = null as any; }).toThrow(TypeError);
    { const h: <T>(x: Array<T>, f: (y = v >>= b) => number) => Array<T> = fn; expect(h).toBe(fn); }
    expect(() => { const h: <T>(x: Array<T>, f: (y = v >>>= b) => number) => Array<T> = null as any; }).toThrow(TypeError);
    { const h: <T>(x: Array<T>, f: (y = v >>>= b) => number) => Array<T> = fn; expect(h).toBe(fn); }
    expect(() => { const h: <T>(x: Array<T>, f: (y = (() => a)()) => number) => Array<T> = null as any; }).toThrow(TypeError);
    { const h: <T>(x: Array<T>, f: (y = (() => a)()) => number) => Array<T> = fn; expect(h).toBe(fn); }
  });

  test("with a nested function type, beside unions", () => {
    expect(() => { const h: (x: number | string, f: (y = a < b) => number) => number | string = null as any; }).toThrow(TypeError);
    { const h: (x: number | string, f: (y = a < b) => number) => number | string = fn; expect(h).toBe(fn); }
    expect(() => { const h: (x: number | string, f: (y = a > b) => number) => number | string = null as any; }).toThrow(TypeError);
    { const h: (x: number | string, f: (y = a > b) => number) => number | string = fn; expect(h).toBe(fn); }
    expect(() => { const h: (x: number | string, f: (y = a <= b) => number) => number | string = null as any; }).toThrow(TypeError);
    { const h: (x: number | string, f: (y = a <= b) => number) => number | string = fn; expect(h).toBe(fn); }
    expect(() => { const h: (x: number | string, f: (y = a >= b) => number) => number | string = null as any; }).toThrow(TypeError);
    { const h: (x: number | string, f: (y = a >= b) => number) => number | string = fn; expect(h).toBe(fn); }
    expect(() => { const h: (x: number | string, f: (y = a << b) => number) => number | string = null as any; }).toThrow(TypeError);
    { const h: (x: number | string, f: (y = a << b) => number) => number | string = fn; expect(h).toBe(fn); }
    expect(() => { const h: (x: number | string, f: (y = a >> b) => number) => number | string = null as any; }).toThrow(TypeError);
    { const h: (x: number | string, f: (y = a >> b) => number) => number | string = fn; expect(h).toBe(fn); }
    expect(() => { const h: (x: number | string, f: (y = a >>> b) => number) => number | string = null as any; }).toThrow(TypeError);
    { const h: (x: number | string, f: (y = a >>> b) => number) => number | string = fn; expect(h).toBe(fn); }
    expect(() => { const h: (x: number | string, f: (y = v <<= b) => number) => number | string = null as any; }).toThrow(TypeError);
    { const h: (x: number | string, f: (y = v <<= b) => number) => number | string = fn; expect(h).toBe(fn); }
    expect(() => { const h: (x: number | string, f: (y = v >>= b) => number) => number | string = null as any; }).toThrow(TypeError);
    { const h: (x: number | string, f: (y = v >>= b) => number) => number | string = fn; expect(h).toBe(fn); }
    expect(() => { const h: (x: number | string, f: (y = v >>>= b) => number) => number | string = null as any; }).toThrow(TypeError);
    { const h: (x: number | string, f: (y = v >>>= b) => number) => number | string = fn; expect(h).toBe(fn); }
    expect(() => { const h: (x: number | string, f: (y = (() => a)()) => number) => number | string = null as any; }).toThrow(TypeError);
    { const h: (x: number | string, f: (y = (() => a)()) => number) => number | string = fn; expect(h).toBe(fn); }
  });
});

describe("a function type of a parameter or a return value refuses a primitive and accepts a function", () => {

  test("an arrow function's parameter type, with a computed key", () => {
    expect(() => ((h: ({ [a < b]: z }) => number) => h)(5 as any)).toThrow(TypeError);
    expect(((h: ({ [a < b]: z }) => number) => h)(fn)).toBe(fn);
    expect(() => ((h: ({ [a > b]: z }) => number) => h)(5 as any)).toThrow(TypeError);
    expect(((h: ({ [a > b]: z }) => number) => h)(fn)).toBe(fn);
    expect(() => ((h: ({ [a <= b]: z }) => number) => h)(5 as any)).toThrow(TypeError);
    expect(((h: ({ [a <= b]: z }) => number) => h)(fn)).toBe(fn);
    expect(() => ((h: ({ [a >= b]: z }) => number) => h)(5 as any)).toThrow(TypeError);
    expect(((h: ({ [a >= b]: z }) => number) => h)(fn)).toBe(fn);
    expect(() => ((h: ({ [a << b]: z }) => number) => h)(5 as any)).toThrow(TypeError);
    expect(((h: ({ [a << b]: z }) => number) => h)(fn)).toBe(fn);
    expect(() => ((h: ({ [a >> b]: z }) => number) => h)(5 as any)).toThrow(TypeError);
    expect(((h: ({ [a >> b]: z }) => number) => h)(fn)).toBe(fn);
    expect(() => ((h: ({ [a >>> b]: z }) => number) => h)(5 as any)).toThrow(TypeError);
    expect(((h: ({ [a >>> b]: z }) => number) => h)(fn)).toBe(fn);
    expect(() => ((h: ({ [v <<= b]: z }) => number) => h)(5 as any)).toThrow(TypeError);
    expect(((h: ({ [v <<= b]: z }) => number) => h)(fn)).toBe(fn);
    expect(() => ((h: ({ [v >>= b]: z }) => number) => h)(5 as any)).toThrow(TypeError);
    expect(((h: ({ [v >>= b]: z }) => number) => h)(fn)).toBe(fn);
    expect(() => ((h: ({ [v >>>= b]: z }) => number) => h)(5 as any)).toThrow(TypeError);
    expect(((h: ({ [v >>>= b]: z }) => number) => h)(fn)).toBe(fn);
    expect(() => ((h: ({ [(() => a)()]: z }) => number) => h)(5 as any)).toThrow(TypeError);
    expect(((h: ({ [(() => a)()]: z }) => number) => h)(fn)).toBe(fn);
  });

  test("an arrow function's parameter type, with a default", () => {
    expect(() => ((h: (x = a < b) => number) => h)(5 as any)).toThrow(TypeError);
    expect(((h: (x = a < b) => number) => h)(fn)).toBe(fn);
    expect(() => ((h: (x = a > b) => number) => h)(5 as any)).toThrow(TypeError);
    expect(((h: (x = a > b) => number) => h)(fn)).toBe(fn);
    expect(() => ((h: (x = a <= b) => number) => h)(5 as any)).toThrow(TypeError);
    expect(((h: (x = a <= b) => number) => h)(fn)).toBe(fn);
    expect(() => ((h: (x = a >= b) => number) => h)(5 as any)).toThrow(TypeError);
    expect(((h: (x = a >= b) => number) => h)(fn)).toBe(fn);
    expect(() => ((h: (x = a << b) => number) => h)(5 as any)).toThrow(TypeError);
    expect(((h: (x = a << b) => number) => h)(fn)).toBe(fn);
    expect(() => ((h: (x = a >> b) => number) => h)(5 as any)).toThrow(TypeError);
    expect(((h: (x = a >> b) => number) => h)(fn)).toBe(fn);
    expect(() => ((h: (x = a >>> b) => number) => h)(5 as any)).toThrow(TypeError);
    expect(((h: (x = a >>> b) => number) => h)(fn)).toBe(fn);
    expect(() => ((h: (x = v <<= b) => number) => h)(5 as any)).toThrow(TypeError);
    expect(((h: (x = v <<= b) => number) => h)(fn)).toBe(fn);
    expect(() => ((h: (x = v >>= b) => number) => h)(5 as any)).toThrow(TypeError);
    expect(((h: (x = v >>= b) => number) => h)(fn)).toBe(fn);
    expect(() => ((h: (x = v >>>= b) => number) => h)(5 as any)).toThrow(TypeError);
    expect(((h: (x = v >>>= b) => number) => h)(fn)).toBe(fn);
    expect(() => ((h: (x = (() => a)()) => number) => h)(5 as any)).toThrow(TypeError);
    expect(((h: (x = (() => a)()) => number) => h)(fn)).toBe(fn);
  });

  test("an arrow function's parameter type, with a nested function type", () => {
    expect(() => ((h: (f: (x = a < b) => number) => number) => h)(5 as any)).toThrow(TypeError);
    expect(((h: (f: (x = a < b) => number) => number) => h)(fn)).toBe(fn);
    expect(() => ((h: (f: (x = a > b) => number) => number) => h)(5 as any)).toThrow(TypeError);
    expect(((h: (f: (x = a > b) => number) => number) => h)(fn)).toBe(fn);
    expect(() => ((h: (f: (x = a <= b) => number) => number) => h)(5 as any)).toThrow(TypeError);
    expect(((h: (f: (x = a <= b) => number) => number) => h)(fn)).toBe(fn);
    expect(() => ((h: (f: (x = a >= b) => number) => number) => h)(5 as any)).toThrow(TypeError);
    expect(((h: (f: (x = a >= b) => number) => number) => h)(fn)).toBe(fn);
    expect(() => ((h: (f: (x = a << b) => number) => number) => h)(5 as any)).toThrow(TypeError);
    expect(((h: (f: (x = a << b) => number) => number) => h)(fn)).toBe(fn);
    expect(() => ((h: (f: (x = a >> b) => number) => number) => h)(5 as any)).toThrow(TypeError);
    expect(((h: (f: (x = a >> b) => number) => number) => h)(fn)).toBe(fn);
    expect(() => ((h: (f: (x = a >>> b) => number) => number) => h)(5 as any)).toThrow(TypeError);
    expect(((h: (f: (x = a >>> b) => number) => number) => h)(fn)).toBe(fn);
    expect(() => ((h: (f: (x = v <<= b) => number) => number) => h)(5 as any)).toThrow(TypeError);
    expect(((h: (f: (x = v <<= b) => number) => number) => h)(fn)).toBe(fn);
    expect(() => ((h: (f: (x = v >>= b) => number) => number) => h)(5 as any)).toThrow(TypeError);
    expect(((h: (f: (x = v >>= b) => number) => number) => h)(fn)).toBe(fn);
    expect(() => ((h: (f: (x = v >>>= b) => number) => number) => h)(5 as any)).toThrow(TypeError);
    expect(((h: (f: (x = v >>>= b) => number) => number) => h)(fn)).toBe(fn);
    expect(() => ((h: (f: (x = (() => a)()) => number) => number) => h)(5 as any)).toThrow(TypeError);
    expect(((h: (f: (x = (() => a)()) => number) => number) => h)(fn)).toBe(fn);
  });

  test("a method's parameter type, with a computed key", () => {
    expect(() => ({ m(h: ({ [a < b]: z }) => number) { return h; } }).m(5 as any)).toThrow(TypeError);
    expect(({ m(h: ({ [a < b]: z }) => number) { return h; } }).m(fn)).toBe(fn);
    expect(() => ({ m(h: ({ [a > b]: z }) => number) { return h; } }).m(5 as any)).toThrow(TypeError);
    expect(({ m(h: ({ [a > b]: z }) => number) { return h; } }).m(fn)).toBe(fn);
    expect(() => ({ m(h: ({ [a <= b]: z }) => number) { return h; } }).m(5 as any)).toThrow(TypeError);
    expect(({ m(h: ({ [a <= b]: z }) => number) { return h; } }).m(fn)).toBe(fn);
    expect(() => ({ m(h: ({ [a >= b]: z }) => number) { return h; } }).m(5 as any)).toThrow(TypeError);
    expect(({ m(h: ({ [a >= b]: z }) => number) { return h; } }).m(fn)).toBe(fn);
    expect(() => ({ m(h: ({ [a << b]: z }) => number) { return h; } }).m(5 as any)).toThrow(TypeError);
    expect(({ m(h: ({ [a << b]: z }) => number) { return h; } }).m(fn)).toBe(fn);
    expect(() => ({ m(h: ({ [a >> b]: z }) => number) { return h; } }).m(5 as any)).toThrow(TypeError);
    expect(({ m(h: ({ [a >> b]: z }) => number) { return h; } }).m(fn)).toBe(fn);
    expect(() => ({ m(h: ({ [a >>> b]: z }) => number) { return h; } }).m(5 as any)).toThrow(TypeError);
    expect(({ m(h: ({ [a >>> b]: z }) => number) { return h; } }).m(fn)).toBe(fn);
    expect(() => ({ m(h: ({ [v <<= b]: z }) => number) { return h; } }).m(5 as any)).toThrow(TypeError);
    expect(({ m(h: ({ [v <<= b]: z }) => number) { return h; } }).m(fn)).toBe(fn);
    expect(() => ({ m(h: ({ [v >>= b]: z }) => number) { return h; } }).m(5 as any)).toThrow(TypeError);
    expect(({ m(h: ({ [v >>= b]: z }) => number) { return h; } }).m(fn)).toBe(fn);
    expect(() => ({ m(h: ({ [v >>>= b]: z }) => number) { return h; } }).m(5 as any)).toThrow(TypeError);
    expect(({ m(h: ({ [v >>>= b]: z }) => number) { return h; } }).m(fn)).toBe(fn);
    expect(() => ({ m(h: ({ [(() => a)()]: z }) => number) { return h; } }).m(5 as any)).toThrow(TypeError);
    expect(({ m(h: ({ [(() => a)()]: z }) => number) { return h; } }).m(fn)).toBe(fn);
  });

  test("a method's parameter type, with a default", () => {
    expect(() => ({ m(h: (x = a < b) => number) { return h; } }).m(5 as any)).toThrow(TypeError);
    expect(({ m(h: (x = a < b) => number) { return h; } }).m(fn)).toBe(fn);
    expect(() => ({ m(h: (x = a > b) => number) { return h; } }).m(5 as any)).toThrow(TypeError);
    expect(({ m(h: (x = a > b) => number) { return h; } }).m(fn)).toBe(fn);
    expect(() => ({ m(h: (x = a <= b) => number) { return h; } }).m(5 as any)).toThrow(TypeError);
    expect(({ m(h: (x = a <= b) => number) { return h; } }).m(fn)).toBe(fn);
    expect(() => ({ m(h: (x = a >= b) => number) { return h; } }).m(5 as any)).toThrow(TypeError);
    expect(({ m(h: (x = a >= b) => number) { return h; } }).m(fn)).toBe(fn);
    expect(() => ({ m(h: (x = a << b) => number) { return h; } }).m(5 as any)).toThrow(TypeError);
    expect(({ m(h: (x = a << b) => number) { return h; } }).m(fn)).toBe(fn);
    expect(() => ({ m(h: (x = a >> b) => number) { return h; } }).m(5 as any)).toThrow(TypeError);
    expect(({ m(h: (x = a >> b) => number) { return h; } }).m(fn)).toBe(fn);
    expect(() => ({ m(h: (x = a >>> b) => number) { return h; } }).m(5 as any)).toThrow(TypeError);
    expect(({ m(h: (x = a >>> b) => number) { return h; } }).m(fn)).toBe(fn);
    expect(() => ({ m(h: (x = v <<= b) => number) { return h; } }).m(5 as any)).toThrow(TypeError);
    expect(({ m(h: (x = v <<= b) => number) { return h; } }).m(fn)).toBe(fn);
    expect(() => ({ m(h: (x = v >>= b) => number) { return h; } }).m(5 as any)).toThrow(TypeError);
    expect(({ m(h: (x = v >>= b) => number) { return h; } }).m(fn)).toBe(fn);
    expect(() => ({ m(h: (x = v >>>= b) => number) { return h; } }).m(5 as any)).toThrow(TypeError);
    expect(({ m(h: (x = v >>>= b) => number) { return h; } }).m(fn)).toBe(fn);
    expect(() => ({ m(h: (x = (() => a)()) => number) { return h; } }).m(5 as any)).toThrow(TypeError);
    expect(({ m(h: (x = (() => a)()) => number) { return h; } }).m(fn)).toBe(fn);
  });

  test("a method's parameter type, with a nested function type", () => {
    expect(() => ({ m(h: (f: (x = a < b) => number) => number) { return h; } }).m(5 as any)).toThrow(TypeError);
    expect(({ m(h: (f: (x = a < b) => number) => number) { return h; } }).m(fn)).toBe(fn);
    expect(() => ({ m(h: (f: (x = a > b) => number) => number) { return h; } }).m(5 as any)).toThrow(TypeError);
    expect(({ m(h: (f: (x = a > b) => number) => number) { return h; } }).m(fn)).toBe(fn);
    expect(() => ({ m(h: (f: (x = a <= b) => number) => number) { return h; } }).m(5 as any)).toThrow(TypeError);
    expect(({ m(h: (f: (x = a <= b) => number) => number) { return h; } }).m(fn)).toBe(fn);
    expect(() => ({ m(h: (f: (x = a >= b) => number) => number) { return h; } }).m(5 as any)).toThrow(TypeError);
    expect(({ m(h: (f: (x = a >= b) => number) => number) { return h; } }).m(fn)).toBe(fn);
    expect(() => ({ m(h: (f: (x = a << b) => number) => number) { return h; } }).m(5 as any)).toThrow(TypeError);
    expect(({ m(h: (f: (x = a << b) => number) => number) { return h; } }).m(fn)).toBe(fn);
    expect(() => ({ m(h: (f: (x = a >> b) => number) => number) { return h; } }).m(5 as any)).toThrow(TypeError);
    expect(({ m(h: (f: (x = a >> b) => number) => number) { return h; } }).m(fn)).toBe(fn);
    expect(() => ({ m(h: (f: (x = a >>> b) => number) => number) { return h; } }).m(5 as any)).toThrow(TypeError);
    expect(({ m(h: (f: (x = a >>> b) => number) => number) { return h; } }).m(fn)).toBe(fn);
    expect(() => ({ m(h: (f: (x = v <<= b) => number) => number) { return h; } }).m(5 as any)).toThrow(TypeError);
    expect(({ m(h: (f: (x = v <<= b) => number) => number) { return h; } }).m(fn)).toBe(fn);
    expect(() => ({ m(h: (f: (x = v >>= b) => number) => number) { return h; } }).m(5 as any)).toThrow(TypeError);
    expect(({ m(h: (f: (x = v >>= b) => number) => number) { return h; } }).m(fn)).toBe(fn);
    expect(() => ({ m(h: (f: (x = v >>>= b) => number) => number) { return h; } }).m(5 as any)).toThrow(TypeError);
    expect(({ m(h: (f: (x = v >>>= b) => number) => number) { return h; } }).m(fn)).toBe(fn);
    expect(() => ({ m(h: (f: (x = (() => a)()) => number) => number) { return h; } }).m(5 as any)).toThrow(TypeError);
    expect(({ m(h: (f: (x = (() => a)()) => number) => number) { return h; } }).m(fn)).toBe(fn);
  });

  test("an arrow function's return type, with a computed key", () => {
    expect(() => ((): ({ [a < b]: z }) => number => 5 as any)()).toThrow(TypeError);
    expect(((): ({ [a < b]: z }) => number => fn)()).toBe(fn);
    expect(() => ((): ({ [a > b]: z }) => number => 5 as any)()).toThrow(TypeError);
    expect(((): ({ [a > b]: z }) => number => fn)()).toBe(fn);
    expect(() => ((): ({ [a <= b]: z }) => number => 5 as any)()).toThrow(TypeError);
    expect(((): ({ [a <= b]: z }) => number => fn)()).toBe(fn);
    expect(() => ((): ({ [a >= b]: z }) => number => 5 as any)()).toThrow(TypeError);
    expect(((): ({ [a >= b]: z }) => number => fn)()).toBe(fn);
    expect(() => ((): ({ [a << b]: z }) => number => 5 as any)()).toThrow(TypeError);
    expect(((): ({ [a << b]: z }) => number => fn)()).toBe(fn);
    expect(() => ((): ({ [a >> b]: z }) => number => 5 as any)()).toThrow(TypeError);
    expect(((): ({ [a >> b]: z }) => number => fn)()).toBe(fn);
    expect(() => ((): ({ [a >>> b]: z }) => number => 5 as any)()).toThrow(TypeError);
    expect(((): ({ [a >>> b]: z }) => number => fn)()).toBe(fn);
    expect(() => ((): ({ [v <<= b]: z }) => number => 5 as any)()).toThrow(TypeError);
    expect(((): ({ [v <<= b]: z }) => number => fn)()).toBe(fn);
    expect(() => ((): ({ [v >>= b]: z }) => number => 5 as any)()).toThrow(TypeError);
    expect(((): ({ [v >>= b]: z }) => number => fn)()).toBe(fn);
    expect(() => ((): ({ [v >>>= b]: z }) => number => 5 as any)()).toThrow(TypeError);
    expect(((): ({ [v >>>= b]: z }) => number => fn)()).toBe(fn);
    expect(() => ((): ({ [(() => a)()]: z }) => number => 5 as any)()).toThrow(TypeError);
    expect(((): ({ [(() => a)()]: z }) => number => fn)()).toBe(fn);
  });

  test("an arrow function's return type, with a default", () => {
    expect(() => ((): (x = a < b) => number => 5 as any)()).toThrow(TypeError);
    expect(((): (x = a < b) => number => fn)()).toBe(fn);
    expect(() => ((): (x = a > b) => number => 5 as any)()).toThrow(TypeError);
    expect(((): (x = a > b) => number => fn)()).toBe(fn);
    expect(() => ((): (x = a <= b) => number => 5 as any)()).toThrow(TypeError);
    expect(((): (x = a <= b) => number => fn)()).toBe(fn);
    expect(() => ((): (x = a >= b) => number => 5 as any)()).toThrow(TypeError);
    expect(((): (x = a >= b) => number => fn)()).toBe(fn);
    expect(() => ((): (x = a << b) => number => 5 as any)()).toThrow(TypeError);
    expect(((): (x = a << b) => number => fn)()).toBe(fn);
    expect(() => ((): (x = a >> b) => number => 5 as any)()).toThrow(TypeError);
    expect(((): (x = a >> b) => number => fn)()).toBe(fn);
    expect(() => ((): (x = a >>> b) => number => 5 as any)()).toThrow(TypeError);
    expect(((): (x = a >>> b) => number => fn)()).toBe(fn);
    expect(() => ((): (x = v <<= b) => number => 5 as any)()).toThrow(TypeError);
    expect(((): (x = v <<= b) => number => fn)()).toBe(fn);
    expect(() => ((): (x = v >>= b) => number => 5 as any)()).toThrow(TypeError);
    expect(((): (x = v >>= b) => number => fn)()).toBe(fn);
    expect(() => ((): (x = v >>>= b) => number => 5 as any)()).toThrow(TypeError);
    expect(((): (x = v >>>= b) => number => fn)()).toBe(fn);
    expect(() => ((): (x = (() => a)()) => number => 5 as any)()).toThrow(TypeError);
    expect(((): (x = (() => a)()) => number => fn)()).toBe(fn);
  });

  test("an arrow function's return type, with a nested function type", () => {
    expect(() => ((): (f: (x = a < b) => number) => number => 5 as any)()).toThrow(TypeError);
    expect(((): (f: (x = a < b) => number) => number => fn)()).toBe(fn);
    expect(() => ((): (f: (x = a > b) => number) => number => 5 as any)()).toThrow(TypeError);
    expect(((): (f: (x = a > b) => number) => number => fn)()).toBe(fn);
    expect(() => ((): (f: (x = a <= b) => number) => number => 5 as any)()).toThrow(TypeError);
    expect(((): (f: (x = a <= b) => number) => number => fn)()).toBe(fn);
    expect(() => ((): (f: (x = a >= b) => number) => number => 5 as any)()).toThrow(TypeError);
    expect(((): (f: (x = a >= b) => number) => number => fn)()).toBe(fn);
    expect(() => ((): (f: (x = a << b) => number) => number => 5 as any)()).toThrow(TypeError);
    expect(((): (f: (x = a << b) => number) => number => fn)()).toBe(fn);
    expect(() => ((): (f: (x = a >> b) => number) => number => 5 as any)()).toThrow(TypeError);
    expect(((): (f: (x = a >> b) => number) => number => fn)()).toBe(fn);
    expect(() => ((): (f: (x = a >>> b) => number) => number => 5 as any)()).toThrow(TypeError);
    expect(((): (f: (x = a >>> b) => number) => number => fn)()).toBe(fn);
    expect(() => ((): (f: (x = v <<= b) => number) => number => 5 as any)()).toThrow(TypeError);
    expect(((): (f: (x = v <<= b) => number) => number => fn)()).toBe(fn);
    expect(() => ((): (f: (x = v >>= b) => number) => number => 5 as any)()).toThrow(TypeError);
    expect(((): (f: (x = v >>= b) => number) => number => fn)()).toBe(fn);
    expect(() => ((): (f: (x = v >>>= b) => number) => number => 5 as any)()).toThrow(TypeError);
    expect(((): (f: (x = v >>>= b) => number) => number => fn)()).toBe(fn);
    expect(() => ((): (f: (x = (() => a)()) => number) => number => 5 as any)()).toThrow(TypeError);
    expect(((): (f: (x = (() => a)()) => number) => number => fn)()).toBe(fn);
  });

  test("a method's return type, with a computed key", () => {
    expect(() => ({ m(): ({ [a < b]: z }) => number { return 5 as any; } }).m()).toThrow(TypeError);
    expect(({ m(): ({ [a < b]: z }) => number { return fn; } }).m()).toBe(fn);
    expect(() => ({ m(): ({ [a > b]: z }) => number { return 5 as any; } }).m()).toThrow(TypeError);
    expect(({ m(): ({ [a > b]: z }) => number { return fn; } }).m()).toBe(fn);
    expect(() => ({ m(): ({ [a <= b]: z }) => number { return 5 as any; } }).m()).toThrow(TypeError);
    expect(({ m(): ({ [a <= b]: z }) => number { return fn; } }).m()).toBe(fn);
    expect(() => ({ m(): ({ [a >= b]: z }) => number { return 5 as any; } }).m()).toThrow(TypeError);
    expect(({ m(): ({ [a >= b]: z }) => number { return fn; } }).m()).toBe(fn);
    expect(() => ({ m(): ({ [a << b]: z }) => number { return 5 as any; } }).m()).toThrow(TypeError);
    expect(({ m(): ({ [a << b]: z }) => number { return fn; } }).m()).toBe(fn);
    expect(() => ({ m(): ({ [a >> b]: z }) => number { return 5 as any; } }).m()).toThrow(TypeError);
    expect(({ m(): ({ [a >> b]: z }) => number { return fn; } }).m()).toBe(fn);
    expect(() => ({ m(): ({ [a >>> b]: z }) => number { return 5 as any; } }).m()).toThrow(TypeError);
    expect(({ m(): ({ [a >>> b]: z }) => number { return fn; } }).m()).toBe(fn);
    expect(() => ({ m(): ({ [v <<= b]: z }) => number { return 5 as any; } }).m()).toThrow(TypeError);
    expect(({ m(): ({ [v <<= b]: z }) => number { return fn; } }).m()).toBe(fn);
    expect(() => ({ m(): ({ [v >>= b]: z }) => number { return 5 as any; } }).m()).toThrow(TypeError);
    expect(({ m(): ({ [v >>= b]: z }) => number { return fn; } }).m()).toBe(fn);
    expect(() => ({ m(): ({ [v >>>= b]: z }) => number { return 5 as any; } }).m()).toThrow(TypeError);
    expect(({ m(): ({ [v >>>= b]: z }) => number { return fn; } }).m()).toBe(fn);
    expect(() => ({ m(): ({ [(() => a)()]: z }) => number { return 5 as any; } }).m()).toThrow(TypeError);
    expect(({ m(): ({ [(() => a)()]: z }) => number { return fn; } }).m()).toBe(fn);
  });

  test("a method's return type, with a default", () => {
    expect(() => ({ m(): (x = a < b) => number { return 5 as any; } }).m()).toThrow(TypeError);
    expect(({ m(): (x = a < b) => number { return fn; } }).m()).toBe(fn);
    expect(() => ({ m(): (x = a > b) => number { return 5 as any; } }).m()).toThrow(TypeError);
    expect(({ m(): (x = a > b) => number { return fn; } }).m()).toBe(fn);
    expect(() => ({ m(): (x = a <= b) => number { return 5 as any; } }).m()).toThrow(TypeError);
    expect(({ m(): (x = a <= b) => number { return fn; } }).m()).toBe(fn);
    expect(() => ({ m(): (x = a >= b) => number { return 5 as any; } }).m()).toThrow(TypeError);
    expect(({ m(): (x = a >= b) => number { return fn; } }).m()).toBe(fn);
    expect(() => ({ m(): (x = a << b) => number { return 5 as any; } }).m()).toThrow(TypeError);
    expect(({ m(): (x = a << b) => number { return fn; } }).m()).toBe(fn);
    expect(() => ({ m(): (x = a >> b) => number { return 5 as any; } }).m()).toThrow(TypeError);
    expect(({ m(): (x = a >> b) => number { return fn; } }).m()).toBe(fn);
    expect(() => ({ m(): (x = a >>> b) => number { return 5 as any; } }).m()).toThrow(TypeError);
    expect(({ m(): (x = a >>> b) => number { return fn; } }).m()).toBe(fn);
    expect(() => ({ m(): (x = v <<= b) => number { return 5 as any; } }).m()).toThrow(TypeError);
    expect(({ m(): (x = v <<= b) => number { return fn; } }).m()).toBe(fn);
    expect(() => ({ m(): (x = v >>= b) => number { return 5 as any; } }).m()).toThrow(TypeError);
    expect(({ m(): (x = v >>= b) => number { return fn; } }).m()).toBe(fn);
    expect(() => ({ m(): (x = v >>>= b) => number { return 5 as any; } }).m()).toThrow(TypeError);
    expect(({ m(): (x = v >>>= b) => number { return fn; } }).m()).toBe(fn);
    expect(() => ({ m(): (x = (() => a)()) => number { return 5 as any; } }).m()).toThrow(TypeError);
    expect(({ m(): (x = (() => a)()) => number { return fn; } }).m()).toBe(fn);
  });

  test("a method's return type, with a nested function type", () => {
    expect(() => ({ m(): (f: (x = a < b) => number) => number { return 5 as any; } }).m()).toThrow(TypeError);
    expect(({ m(): (f: (x = a < b) => number) => number { return fn; } }).m()).toBe(fn);
    expect(() => ({ m(): (f: (x = a > b) => number) => number { return 5 as any; } }).m()).toThrow(TypeError);
    expect(({ m(): (f: (x = a > b) => number) => number { return fn; } }).m()).toBe(fn);
    expect(() => ({ m(): (f: (x = a <= b) => number) => number { return 5 as any; } }).m()).toThrow(TypeError);
    expect(({ m(): (f: (x = a <= b) => number) => number { return fn; } }).m()).toBe(fn);
    expect(() => ({ m(): (f: (x = a >= b) => number) => number { return 5 as any; } }).m()).toThrow(TypeError);
    expect(({ m(): (f: (x = a >= b) => number) => number { return fn; } }).m()).toBe(fn);
    expect(() => ({ m(): (f: (x = a << b) => number) => number { return 5 as any; } }).m()).toThrow(TypeError);
    expect(({ m(): (f: (x = a << b) => number) => number { return fn; } }).m()).toBe(fn);
    expect(() => ({ m(): (f: (x = a >> b) => number) => number { return 5 as any; } }).m()).toThrow(TypeError);
    expect(({ m(): (f: (x = a >> b) => number) => number { return fn; } }).m()).toBe(fn);
    expect(() => ({ m(): (f: (x = a >>> b) => number) => number { return 5 as any; } }).m()).toThrow(TypeError);
    expect(({ m(): (f: (x = a >>> b) => number) => number { return fn; } }).m()).toBe(fn);
    expect(() => ({ m(): (f: (x = v <<= b) => number) => number { return 5 as any; } }).m()).toThrow(TypeError);
    expect(({ m(): (f: (x = v <<= b) => number) => number { return fn; } }).m()).toBe(fn);
    expect(() => ({ m(): (f: (x = v >>= b) => number) => number { return 5 as any; } }).m()).toThrow(TypeError);
    expect(({ m(): (f: (x = v >>= b) => number) => number { return fn; } }).m()).toBe(fn);
    expect(() => ({ m(): (f: (x = v >>>= b) => number) => number { return 5 as any; } }).m()).toThrow(TypeError);
    expect(({ m(): (f: (x = v >>>= b) => number) => number { return fn; } }).m()).toBe(fn);
    expect(() => ({ m(): (f: (x = (() => a)()) => number) => number { return 5 as any; } }).m()).toThrow(TypeError);
    expect(({ m(): (f: (x = (() => a)()) => number) => number { return fn; } }).m()).toBe(fn);
  });
});

describe("a union or an indexed access around such a function type is not enforced", () => {

  test("| null, with a computed key", () => {
    { const h: (({ [a < b]: z }) => number) | null = null; expect(h).toBe(null); }
    { const h: (({ [a > b]: z }) => number) | null = null; expect(h).toBe(null); }
    { const h: (({ [a <= b]: z }) => number) | null = null; expect(h).toBe(null); }
    { const h: (({ [a >= b]: z }) => number) | null = null; expect(h).toBe(null); }
    { const h: (({ [a << b]: z }) => number) | null = null; expect(h).toBe(null); }
    { const h: (({ [a >> b]: z }) => number) | null = null; expect(h).toBe(null); }
    { const h: (({ [a >>> b]: z }) => number) | null = null; expect(h).toBe(null); }
    { const h: (({ [v <<= b]: z }) => number) | null = null; expect(h).toBe(null); }
    { const h: (({ [v >>= b]: z }) => number) | null = null; expect(h).toBe(null); }
    { const h: (({ [v >>>= b]: z }) => number) | null = null; expect(h).toBe(null); }
    { const h: (({ [(() => a)()]: z }) => number) | null = null; expect(h).toBe(null); }
  });

  test("| null, with a default", () => {
    { const h: ((x = a < b) => number) | null = null; expect(h).toBe(null); }
    { const h: ((x = a > b) => number) | null = null; expect(h).toBe(null); }
    { const h: ((x = a <= b) => number) | null = null; expect(h).toBe(null); }
    { const h: ((x = a >= b) => number) | null = null; expect(h).toBe(null); }
    { const h: ((x = a << b) => number) | null = null; expect(h).toBe(null); }
    { const h: ((x = a >> b) => number) | null = null; expect(h).toBe(null); }
    { const h: ((x = a >>> b) => number) | null = null; expect(h).toBe(null); }
    { const h: ((x = v <<= b) => number) | null = null; expect(h).toBe(null); }
    { const h: ((x = v >>= b) => number) | null = null; expect(h).toBe(null); }
    { const h: ((x = v >>>= b) => number) | null = null; expect(h).toBe(null); }
    { const h: ((x = (() => a)()) => number) | null = null; expect(h).toBe(null); }
  });

  test("| string, with a computed key", () => {
    { const h: (({ [a < b]: z }) => number) | string = "s"; expect(h).toBe("s"); }
    { const h: (({ [a > b]: z }) => number) | string = "s"; expect(h).toBe("s"); }
    { const h: (({ [a <= b]: z }) => number) | string = "s"; expect(h).toBe("s"); }
    { const h: (({ [a >= b]: z }) => number) | string = "s"; expect(h).toBe("s"); }
    { const h: (({ [a << b]: z }) => number) | string = "s"; expect(h).toBe("s"); }
    { const h: (({ [a >> b]: z }) => number) | string = "s"; expect(h).toBe("s"); }
    { const h: (({ [a >>> b]: z }) => number) | string = "s"; expect(h).toBe("s"); }
    { const h: (({ [v <<= b]: z }) => number) | string = "s"; expect(h).toBe("s"); }
    { const h: (({ [v >>= b]: z }) => number) | string = "s"; expect(h).toBe("s"); }
    { const h: (({ [v >>>= b]: z }) => number) | string = "s"; expect(h).toBe("s"); }
    { const h: (({ [(() => a)()]: z }) => number) | string = "s"; expect(h).toBe("s"); }
  });

  test("| string, with a default", () => {
    { const h: ((x = a < b) => number) | string = "s"; expect(h).toBe("s"); }
    { const h: ((x = a > b) => number) | string = "s"; expect(h).toBe("s"); }
    { const h: ((x = a <= b) => number) | string = "s"; expect(h).toBe("s"); }
    { const h: ((x = a >= b) => number) | string = "s"; expect(h).toBe("s"); }
    { const h: ((x = a << b) => number) | string = "s"; expect(h).toBe("s"); }
    { const h: ((x = a >> b) => number) | string = "s"; expect(h).toBe("s"); }
    { const h: ((x = a >>> b) => number) | string = "s"; expect(h).toBe("s"); }
    { const h: ((x = v <<= b) => number) | string = "s"; expect(h).toBe("s"); }
    { const h: ((x = v >>= b) => number) | string = "s"; expect(h).toBe("s"); }
    { const h: ((x = v >>>= b) => number) | string = "s"; expect(h).toBe("s"); }
    { const h: ((x = (() => a)()) => number) | string = "s"; expect(h).toBe("s"); }
  });

  test("an indexed access, with a computed key", () => {
    { const h: (({ [a < b]: z }) => number)["length"] = 1; expect(h).toBe(1); }
    { const h: (({ [a > b]: z }) => number)["length"] = 1; expect(h).toBe(1); }
    { const h: (({ [a <= b]: z }) => number)["length"] = 1; expect(h).toBe(1); }
    { const h: (({ [a >= b]: z }) => number)["length"] = 1; expect(h).toBe(1); }
    { const h: (({ [a << b]: z }) => number)["length"] = 1; expect(h).toBe(1); }
    { const h: (({ [a >> b]: z }) => number)["length"] = 1; expect(h).toBe(1); }
    { const h: (({ [a >>> b]: z }) => number)["length"] = 1; expect(h).toBe(1); }
    { const h: (({ [v <<= b]: z }) => number)["length"] = 1; expect(h).toBe(1); }
    { const h: (({ [v >>= b]: z }) => number)["length"] = 1; expect(h).toBe(1); }
    { const h: (({ [v >>>= b]: z }) => number)["length"] = 1; expect(h).toBe(1); }
    { const h: (({ [(() => a)()]: z }) => number)["length"] = 1; expect(h).toBe(1); }
  });

  test("an indexed access, with a default", () => {
    { const h: ((x = a < b) => number)["length"] = 1; expect(h).toBe(1); }
    { const h: ((x = a > b) => number)["length"] = 1; expect(h).toBe(1); }
    { const h: ((x = a <= b) => number)["length"] = 1; expect(h).toBe(1); }
    { const h: ((x = a >= b) => number)["length"] = 1; expect(h).toBe(1); }
    { const h: ((x = a << b) => number)["length"] = 1; expect(h).toBe(1); }
    { const h: ((x = a >> b) => number)["length"] = 1; expect(h).toBe(1); }
    { const h: ((x = a >>> b) => number)["length"] = 1; expect(h).toBe(1); }
    { const h: ((x = v <<= b) => number)["length"] = 1; expect(h).toBe(1); }
    { const h: ((x = v >>= b) => number)["length"] = 1; expect(h).toBe(1); }
    { const h: ((x = v >>>= b) => number)["length"] = 1; expect(h).toBe(1); }
    { const h: ((x = (() => a)()) => number)["length"] = 1; expect(h).toBe(1); }
  });
});

describe("a default whose text holds a backtick or a backslash", () => {
  test("is read whole: the function type refuses a primitive and accepts a function", () => {
    expect(() => { const h: (x = `>${a > b}<`) => number = 5 as any; }).toThrow(TypeError);
    { const h: (x = `>${a > b}<`) => number = fn; expect(h).toBe(fn); }
    expect(() => { const h: (x = `\`>`) => number = 5 as any; }).toThrow(TypeError);
    { const h: (x = `\`>`) => number = fn; expect(h).toBe(fn); }
    expect(() => { const h: (x = /[`\\]>/) => number = 5 as any; }).toThrow(TypeError);
    { const h: (x = /[`\\]>/) => number = fn; expect(h).toBe(fn); }
    expect(() => { const h: (x = "\\>") => number = 5 as any; }).toThrow(TypeError);
    { const h: (x = "\\>") => number = fn; expect(h).toBe(fn); }
    expect(() => { const h: (x = '`>') => number = 5 as any; }).toThrow(TypeError);
    { const h: (x = '`>') => number = fn; expect(h).toBe(fn); }
  });
});

describe("a computed key that starts with a name and `in` is an expression in a parameter's pattern", () => {
  const c = 3;

  test("a function type refuses a primitive and accepts a function", () => {
    expect(() => { const h: ({ [a in b < c]: z }) => number = null as any; }).toThrow(TypeError);
    { const h: ({ [a in b < c]: z }) => number = fn; expect(h).toBe(fn); }
    expect(() => { const h: ({ [a in b > c]: z }) => number = null as any; }).toThrow(TypeError);
    { const h: ({ [a in b > c]: z }) => number = fn; expect(h).toBe(fn); }
    expect(() => { const h: ({ [a in b <= c]: z }) => number = null as any; }).toThrow(TypeError);
    { const h: ({ [a in b <= c]: z }) => number = fn; expect(h).toBe(fn); }
    expect(() => { const h: ({ [a in b >= c]: z }) => number = null as any; }).toThrow(TypeError);
    { const h: ({ [a in b >= c]: z }) => number = fn; expect(h).toBe(fn); }
    expect(() => { const h: ({ [a in b << c]: z }) => number = null as any; }).toThrow(TypeError);
    { const h: ({ [a in b << c]: z }) => number = fn; expect(h).toBe(fn); }
    expect(() => { const h: ({ [a in b >> c]: z }) => number = null as any; }).toThrow(TypeError);
    { const h: ({ [a in b >> c]: z }) => number = fn; expect(h).toBe(fn); }
    expect(() => { const h: ({ [a in b >>> c]: z }) => number = null as any; }).toThrow(TypeError);
    { const h: ({ [a in b >>> c]: z }) => number = fn; expect(h).toBe(fn); }
    expect(() => { const h: ({ [a in (b >= c)]: z }) => number = null as any; }).toThrow(TypeError);
    { const h: ({ [a in (b >= c)]: z }) => number = fn; expect(h).toBe(fn); }
    expect(() => { const h: ({ [a in b[c > 1]]: z }) => number = null as any; }).toThrow(TypeError);
    { const h: ({ [a in b[c > 1]]: z }) => number = fn; expect(h).toBe(fn); }
    expect(() => { const h: ({ [a in fn(() => c)]: z }) => number = null as any; }).toThrow(TypeError);
    { const h: ({ [a in fn(() => c)]: z }) => number = fn; expect(h).toBe(fn); }
    expect(() => { const h: ({ [a in b / c > 1]: z }) => number = null as any; }).toThrow(TypeError);
    { const h: ({ [a in b / c > 1]: z }) => number = fn; expect(h).toBe(fn); }
    expect(() => { const h: ({ [a in (b as Array<number>) >= c]: z }) => number = null as any; }).toThrow(TypeError);
    { const h: ({ [a in (b as Array<number>) >= c]: z }) => number = fn; expect(h).toBe(fn); }
    expect(() => { const h: ({ [a in b >= c as void]: z }) => number = null as any; }).toThrow(TypeError);
    { const h: ({ [a in b >= c as void]: z }) => number = fn; expect(h).toBe(fn); }
    expect(() => { const h: ({ [a in b > b.void]: z }) => number = null as any; }).toThrow(TypeError);
    { const h: ({ [a in b > b.void]: z }) => number = fn; expect(h).toBe(fn); }
  });

  test("so does one whose pattern is nested or comes later in the list", () => {
    expect(() => { const h: ({ p: { [a in b < c]: z } }) => number = null as any; }).toThrow(TypeError);
    { const h: ({ p: { [a in b < c]: z } }) => number = fn; expect(h).toBe(fn); }
    expect(() => { const h: ({ p: { [a in b >= c]: z } }) => number = null as any; }).toThrow(TypeError);
    { const h: ({ p: { [a in b >= c]: z } }) => number = fn; expect(h).toBe(fn); }
    expect(() => { const h: ([{ [a in b < c]: z }]) => number = null as any; }).toThrow(TypeError);
    { const h: ([{ [a in b < c]: z }]) => number = fn; expect(h).toBe(fn); }
    expect(() => { const h: ([{ [a in b >= c]: z }]) => number = null as any; }).toThrow(TypeError);
    { const h: ([{ [a in b >= c]: z }]) => number = fn; expect(h).toBe(fn); }
    expect(() => { const h: (...[{ [a in b < c]: z }]) => number = null as any; }).toThrow(TypeError);
    { const h: (...[{ [a in b < c]: z }]) => number = fn; expect(h).toBe(fn); }
    expect(() => { const h: (...[{ [a in b >= c]: z }]) => number = null as any; }).toThrow(TypeError);
    { const h: (...[{ [a in b >= c]: z }]) => number = fn; expect(h).toBe(fn); }
    expect(() => { const h: (...{ [a in b < c]: z }) => number = null as any; }).toThrow(TypeError);
    { const h: (...{ [a in b < c]: z }) => number = fn; expect(h).toBe(fn); }
    expect(() => { const h: (...{ [a in b >= c]: z }) => number = null as any; }).toThrow(TypeError);
    { const h: (...{ [a in b >= c]: z }) => number = fn; expect(h).toBe(fn); }
    expect(() => { const h: (public { [a in b < c]: z }) => number = null as any; }).toThrow(TypeError);
    { const h: (public { [a in b < c]: z }) => number = fn; expect(h).toBe(fn); }
    expect(() => { const h: (private readonly { [a in b >= c]: z }) => number = null as any; }).toThrow(TypeError);
    { const h: (private readonly { [a in b >= c]: z }) => number = fn; expect(h).toBe(fn); }
    expect(() => { const h: (x: number, { [a in b < c]: z }: object) => number = null as any; }).toThrow(TypeError);
    { const h: (x: number, { [a in b < c]: z }: object) => number = fn; expect(h).toBe(fn); }
    expect(() => { const h: (x: number, { [a in b >= c]: z }: object) => number = null as any; }).toThrow(TypeError);
    { const h: (x: number, { [a in b >= c]: z }: object) => number = fn; expect(h).toBe(fn); }
    expect(() => { const h: new ({ [a in b < c]: z }) => object = null as any; }).toThrow(TypeError);
    { const h: new ({ [a in b < c]: z }) => object = fn; expect(h).toBe(fn); }
    expect(() => { const h: new ({ [a in b >= c]: z }) => object = null as any; }).toThrow(TypeError);
    { const h: new ({ [a in b >= c]: z }) => object = fn; expect(h).toBe(fn); }
    expect(() => { const h: <T>({ [a in b < c]: z }: Array<T>) => Array<T> = null as any; }).toThrow(TypeError);
    { const h: <T>({ [a in b < c]: z }: Array<T>) => Array<T> = fn; expect(h).toBe(fn); }
    expect(() => { const h: <T>({ [a in b >= c]: z }: Array<T>) => Array<T> = null as any; }).toThrow(TypeError);
    { const h: <T>({ [a in b >= c]: z }: Array<T>) => Array<T> = fn; expect(h).toBe(fn); }
  });

  test("a union around such a function type accepts its other member", () => {
    { const h: (({ [a in b < c]: z }) => number) | string = "s"; expect(h).toBe("s"); }
    { const h: (({ [a in b > c]: z }) => number) | string = "s"; expect(h).toBe("s"); }
    { const h: (({ [a in b <= c]: z }) => number) | string = "s"; expect(h).toBe("s"); }
    { const h: (({ [a in b >= c]: z }) => number) | string = "s"; expect(h).toBe("s"); }
    { const h: (({ [a in b << c]: z }) => number) | string = "s"; expect(h).toBe("s"); }
    { const h: (({ [a in b >> c]: z }) => number) | string = "s"; expect(h).toBe("s"); }
    { const h: (({ [a in b >>> c]: z }) => number) | string = "s"; expect(h).toBe("s"); }
    { const h: (({ [a in (b >= c)]: z }) => number) | string = "s"; expect(h).toBe("s"); }
    { const h: (({ [a in b[c > 1]]: z }) => number) | string = "s"; expect(h).toBe("s"); }
    { const h: (({ [a in fn(() => c)]: z }) => number) | string = "s"; expect(h).toBe("s"); }
    { const h: (({ [a in b / c > 1]: z }) => number) | string = "s"; expect(h).toBe("s"); }
    { const h: (({ [a in (b as Array<number>) >= c]: z }) => number) | string = "s"; expect(h).toBe("s"); }
  });

  test("so does one inside a mapped type's key", () => {
    { const h: ({ [K in (({ [a in b < c]: z }) => number) | keyof T]: number }) = { a: 1 }; expect(h.a).toBe(1); }
    { const h: ({ [K in (({ [a in b >= c]: z }) => number) | keyof T]: number }) = { a: 1 }; expect(h.a).toBe(1); }
  });

  test("so does one inside eight mapped types' keys, and past them a key is a mapped type's", async () => {
    // At each level `| keyof T` keeps the key from being an expression.
    { const h: ({ [K in ({ [K in ({ [K in ({ [K in ({ [K in ({ [K in ({ [K in ({ [K in (({ [a in b < c]: z }) => number) | keyof T]: number }) | keyof T]: number }) | keyof T]: number }) | keyof T]: number }) | keyof T]: number }) | keyof T]: number }) | keyof T]: number }) | keyof T]: number }) = { a: 1 }; expect(h.a).toBe(1); }
    await expect(import("./helpers/key-in-nine-mapped-types.ts")).rejects.toThrow(SyntaxError);
  });

  test("a function type in an arrow function's return type is read whole", () => {
    const less = (): (({ [a in b < c]: z }) => number) => fn;
    expect(less()).toBe(fn);
    const greater = (): (({ [a in b >= c]: z }) => number) => fn;
    expect(greater()).toBe(fn);
  });

  // The next four tests guard what stays as it was: a key without its last
  // operand, a mapped type, also near the nesting limit, and an arrow function's
  // own return type.
  test("a key without its last operand is no expression", async () => {
    await expect(import("./helpers/key-ending-in-greater.ts")).rejects.toThrow(SyntaxError);
    await expect(import("./helpers/key-ending-in-slash.ts")).rejects.toThrow(SyntaxError);
  });

  test("a mapped type in parentheses is still read as one", () => {
    { const h: ({ [K in string]: number }) = { a: 1 }; expect(h.a).toBe(1); }
    { const h: ({ [K in keyof T]: number }) = { a: 1 }; expect(h.a).toBe(1); }
    { const h: ({ [K in Array<Array<string>>]: number }) = { a: 1 }; expect(h.a).toBe(1); }
    { const h: ({ [K in keyof T as Exclude<K, "a">]: number }) = { a: 1 }; expect(h.a).toBe(1); }
    { const h: ({ [K in A extends B ? C : D]: number }) = { a: 1 }; expect(h.a).toBe(1); }
    { const h: ({ [K in "a" | "b"]: number }) = { a: 1 }; expect(h.a).toBe(1); }
  });

  test("a mapped type near the nesting limit is still read as one", async () => {
    expect((await import("./helpers/mapped-type-near-the-nesting-limit.ts")).value.length).toBe(0);
  });

  test("an arrow function's return type that holds a mapped type is not its parameter list", () => {
    const make = (): ({ [K in string]: number }) => ({ a: 1 });
    expect(make().a).toBe(1);
  });
});

describe("an asserted type `void` in a parameter's default or key", () => {
  test("is complete, so a slash after it divides", () => {
    expect(() => { const h: (x = c as void / 2) => number = null as any; }).toThrow(TypeError);
    { const h: (x = c as void / 2) => number = fn; expect(h).toBe(fn); }
    expect(() => { const h: ({ [a in b >= c as void / 2]: z }) => number = null as any; }).toThrow(TypeError);
    { const h: ({ [a in b >= c as void / 2]: z }) => number = fn; expect(h).toBe(fn); }
  });
});

describe("a property named `void` in a parameter's default", () => {
  test("is a whole operand", () => {
    expect(() => { const h: (x = b.void) => number = null as any; }).toThrow(TypeError);
    { const h: (x = b.void) => number = fn; expect(h).toBe(fn); }
    expect(() => { const h: (x = b.void / c) => number = null as any; }).toThrow(TypeError);
    { const h: (x = b.void / c) => number = fn; expect(h).toBe(fn); }
    expect(() => { const h: (x = b.void < c) => number = null as any; }).toThrow(TypeError);
    { const h: (x = b.void < c) => number = fn; expect(h).toBe(fn); }
    expect(() => { const h: (x = b.void as number) => number = null as any; }).toThrow(TypeError);
    { const h: (x = b.void as number) => number = fn; expect(h).toBe(fn); }
  });
});
