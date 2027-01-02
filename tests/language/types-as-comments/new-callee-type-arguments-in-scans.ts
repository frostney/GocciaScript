/*---
description: Type arguments after a template, a class, a function, a literal or another new in the callee of new belong to new where a scan reads ahead too
features: [types-as-comments, new-expression, default-parameters]
---*/

class Box<T, U = T> {
  value: T | undefined;
  constructor(value?: T) { this.value = value; }
  valueOf(): number { return 6; }
}
const tag = (strings: TemplateStringsArray) => Object.assign(class extends Box<string> {}, { Box });
class Holder<T> { Box = Box; }
const list = Object.assign([1], { Box });

// prettier-ignore
describe("the callee of new, read ahead in an arrow function's parameter default", () => {
  test("a template", () => {
    const f = (a = new tag`t`<number> / 2, b = new tag`t`.Box<number> / 2, c = new tag`${1}`.Box<number, string> / 3) => [a, b, c];
    expect(f()).toEqual([3, 3, 2]);
  });

  test("a class expression, whose own heritage has a new", () => {
    const f = (
      a = new class { static Box = Box; }.Box<number> / 2,
      b = new class A<K> extends tag`t`<K> { static Box = Box; }.Box<number, string> / 2,
      c = new class extends new Holder<number>().Box<number> {}<number> / 3,
      d = new class extends class extends Box<number> {} {}<number> / 3,
    ) => [a, b, c, d];
    expect(f()).toEqual([3, 3, 2, 2]);
  });

  test("an object literal, an array and a parenthesized class", () => {
    const f = (a = new { Box }.Box<number> / 2, b = new [Box][0]<number> / 2, c = new (class extends Box<number> {})<number> / 3) => [a, b, c];
    expect(f()).toEqual([3, 3, 2]);
  });

  test("another new that has its arguments", () => {
    const f = (a = new new Holder().Box<number> / 2, b = new new Holder<number>().Box<number, string> / 2) => [a, b];
    expect(f()).toEqual([3, 3]);
  });

  test("the same inside brackets, a template and a nested function", () => {
    const f = (
      a = [new tag`t`.Box<number> / 2, new class { static Box = Box; }.Box<number> / 3],
      b = `${new new Holder().Box<number, string> / 2}`,
      c = () => { return new { Box }.Box<number> / 2; },
      d = (e = new tag`t`<number> / 3) => e,
    ) => [a, b, c(), d()];
    expect(f()).toEqual([[3, 2], "3", 3, 2]);
  });

  test("a conditional's branch with a return type", () => {
    const f = (a = list ? (x: number): number => new tag`t`.Box<number, string> / x : 1) => a;
    expect((f() as (x: number) => number)(2)).toBe(3);
  });

  test("a new that has its arguments leaves the next < a comparison", () => {
    const [b, c] = [1, 2];
    const f = (a = new Box().valueOf() < b, d = new Holder().Box.length < c, e = new Box() > (c)) => [a, d, e];
    expect(f()).toEqual([false, true, true]);
  });
});
