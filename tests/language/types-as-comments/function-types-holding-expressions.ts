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

describe("a variable's function type", () => {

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

describe("a function type of a parameter or a return value", () => {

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

describe("a type around such a function type", () => {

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
  test("is read whole, and the function type is enforced", () => {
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

describe("a return type whose function type has a parameter named is", () => {

  test("(is: number) => number", () => {
    expect(() => ((): (is: number) => number => 5 as any)()).toThrow(TypeError);
    expect(((): (is: number) => number => fn)()).toBe(fn);
    expect(() => ({ m(): (is: number) => number { return 5 as any; } }).m()).toThrow(TypeError);
    expect(({ m(): (is: number) => number { return fn; } }).m()).toBe(fn);
  });

  test("(is = a > b) => number", () => {
    expect(() => ((): (is = a > b) => number => 5 as any)()).toThrow(TypeError);
    expect(((): (is = a > b) => number => fn)()).toBe(fn);
    expect(() => ({ m(): (is = a > b) => number { return 5 as any; } }).m()).toThrow(TypeError);
    expect(({ m(): (is = a > b) => number { return fn; } }).m()).toBe(fn);
  });

  test("(is?: number) => number", () => {
    expect(() => ((): (is?: number) => number => 5 as any)()).toThrow(TypeError);
    expect(((): (is?: number) => number => fn)()).toBe(fn);
    expect(() => ({ m(): (is?: number) => number { return 5 as any; } }).m()).toThrow(TypeError);
    expect(({ m(): (is?: number) => number { return fn; } }).m()).toBe(fn);
  });

  test("<is>(x: is) => is", () => {
    expect(() => ((): <is>(x: is) => is => 5 as any)()).toThrow(TypeError);
    expect(((): <is>(x: is) => is => fn)()).toBe(fn);
    expect(() => ({ m(): <is>(x: is) => is { return 5 as any; } }).m()).toThrow(TypeError);
    expect(({ m(): <is>(x: is) => is { return fn; } }).m()).toBe(fn);
  });
});
