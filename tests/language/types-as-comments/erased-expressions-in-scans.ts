/*---
description: >
  An expression in a type's computed key or in a default of its parameters
  never runs, so it is read as TypeScript's parser reads it wherever it
  stands: inside further brackets, in a type alias or an interface, and in a
  scan ahead over an arrow function's parameters (#3823).
features: [types-as-comments]
---*/

const f = (x) => x;
const a = 4;
const b = 2;
const c = 1;

describe("an expression that a type erases", () => {
  test("divides after a type argument list inside brackets", () => {
    let v: { [(a<b> / c)]: 1 } = 1;
    let w: { [[a<b> / c]]: 1 } = 2;
    let x: { [{ k: a<b> / c }]: 1 } = 3;
    let y: { [f(a<b> / c)]: 1 } = 4;
    let z: { [`${a<b> / c}`]: 1 } = 5;
    let u: { [() => { return a<b> / c; }]: 1 } = 6;
    let t: { [class { k = a<b> / c }]: 1 } = 7;
    let s: { [class extends (a<b> / c) {}]: 1 } = 8;
    expect([v, w, x, y, z, u, t, s]).toEqual([1, 2, 3, 4, 5, 6, 7, 8]);
  });

  test("divides after one in a type alias and an interface", () => {
    type V = { [a<b> / c]: 1 };
    type W = (p = a<b> / c, q = 3) => void;
    interface I { [a<b> / c]: 1 }
    interface J { m(p: { [(a<b> / c)]: 1 }): V }
    expect(a / b).toBe(2);
  });

  test("divides after one in a type that a default asserts", () => {
    const g = (x = a as { [a<b> / 2]: 1 }) => x;
    const h = (x = a as { [(a<b> / 2)]: 1 }, y = b) => x + y;
    const k = (x = a as (p: { [a<b> / 2]: 1 }) => void) => x;
    expect([g(), h(), k()]).toEqual([4, 6, 4]);
  });

  test("keeps the comparison with a regular expression in a default that runs", () => {
    const g = (x = [a < b > /[)]/.lastIndex], y = "/") => x;
    const h = (x = f(a < b > /[)]/.lastIndex), y = "/") => x;
    expect(g()).toEqual([false]);
    expect(h()).toBe(false);
  });

  test("takes a default in a function type in a type argument list", () => {
    let v: { [f<(x = 1) => T> / b]: 1 } = 1;
    let w: { [f<({ k = 1, l: m = 2 }, [n = 3]) => T>(1)]: 1 } = 2;
    let x: (p = f<(x = 1) => T, U>(1), q = 3) => void = () => {};
    let y: { [(f<(x = a > b ? f<(y = 1) => T, U>(1) : 2) => T, U>(1))]: 1 } = 4;
    type V = { [new C<(x: T = 1) => T, U>(1)]: 1 };
    const g = (x = a as { [f<(x = 1) => T, U>(1)]: 1 }) => x;
    expect([v, w, typeof x, y, g()]).toEqual([1, 2, "function", 4, 4]);
  });

  test("takes a function that returns a function type", () => {
    let v: { [function (): () => { x: 1 } { return 1; }]: 1 } = 1;
    let w: { [function (): new () => { x: 1 } { return 1; }]: 1 } = 2;
    let x: { [function (): <X>() => { x: 1 } { return 1; } / 2]: 1 } = 3;
    let y: { [(async function (): () => { x: 1 } { return 1; })]: 1 } = 4;
    type V = { [function (): () => { x: 1 } { return 1; }]: 1 };
    expect([v, w, x, y]).toEqual([1, 2, 3, 4]);
  });

  test("divides after a decorated class", () => {
    type V = { [@a(1) class {} / [f]]: 1 };
    let v: { [(@a class {} / (`x`) / 2)]: 1 } = 1;
    let w: { [{ k: @a.b class K extends f<c> {} / f(a, {}) }]: 1 } = 2;
    type X = (p = @a class {} / @a class {} satisfies T) => void;
    expect([v, w]).toEqual([1, 2]);
  });

  test("takes a decorated class on two lines in a template", () => {
    let v: { [`${@a class
      {}}`]: 1 } = 1;
    let w: { [`${@a
      class
      {}}`]: 1 } = 2;
    let x: { [`${@a.b() class K
      extends f<T>
      { m() { return /[}]/; } }}${b}`]: 1 } = 3;
    expect([v, w, x]).toEqual([1, 2, 3]);
  });

  test("takes a ';' in a class or a method after an arrow function with a return type", () => {
    type T = any;
    let v: { [a ? (x): T => 1 : class extends f<T> { x = 1; }]: 1 } = 1;
    let w: { [a ? (x): T => 1 : [class K<U> { x = 1; }, function (): T { a; }]]: 1 } = 2;
    let y: (p = a ? (x): T => (1) : { m(): T { a; }, get n(): T { a; } }) => void = () => {};
    type V = { [a ? (x): T => 1 : class implements D<T> { x = 1; }]: 1 };
    interface I { [a ? (x): { a: 1; b: 2 } => 1 : { m(): { a: 1; b: 2 } { a; } }]: 1 }
    expect([v, w, typeof y]).toEqual([1, 2, "function"]);
  });
});
