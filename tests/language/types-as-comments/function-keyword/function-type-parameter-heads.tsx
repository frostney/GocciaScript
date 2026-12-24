/*---
description: Generic function declarations and expressions, including anonymous generator expressions, run in TSX
features: [jsx, types-as-comments]
---*/

const createElement = (tag: unknown, props: unknown, ...children: unknown[]) => ({
  tag,
  props,
  children,
});

describe("generic function heads in TSX", () => {
  test("function declarations of all four kinds run beside an element", async () => {
    interface Wrap<T> {
      value: T;
    }
    function declTwo<T extends Wrap<string>>(v: T): T {
      return v;
    }
    function* genDecl<T extends Wrap<Wrap<number>>>(v: T) {
      yield v;
    }
    async function asyncDecl<T = Wrap<string>>(v: T): Promise<T> {
      return v;
    }
    async function* asyncGenDecl<T extends Wrap<string>>(v: T) {
      yield v;
    }

    const w = { value: "x" };
    const ww = { value: { value: 5 } };
    const el = <div>{declTwo(w).value}</div>;
    expect(el.children).toEqual(["x"]);
    expect(genDecl(ww).next().value).toBe(ww);
    expect(await asyncDecl(w)).toBe(w);
    expect((await asyncGenDecl(w).next()).value).toBe(w);
  });

  test("function expressions of all four kinds run beside an element", async () => {
    interface Wrap<T> {
      value: T;
    }
    const plain = function <T extends Wrap<string>>(v: T): T {
      return v;
    };
    const gen = function* <T extends Wrap<Wrap<number>>>(v: T) {
      yield v;
    };
    const asyncFn = async function <T = Wrap<string>>(v: T): Promise<T> {
      return v;
    };
    const asyncGen = async function* <T extends Wrap<string>>(v: T) {
      yield v;
    };

    const w = { value: "x" };
    const ww = { value: { value: 5 } };
    const el = <div>{plain(w).value}</div>;
    expect(el.children).toEqual(["x"]);
    expect(gen(ww).next().value).toBe(ww);
    expect(await asyncFn(w)).toBe(w);
    expect((await asyncGen(w).next()).value).toBe(w);
  });
});
