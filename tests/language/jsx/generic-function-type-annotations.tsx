/*---
description: A generic function type is read as a type in every type annotation it can stand in, and an element after a type annotation, or after a colon that is no annotation's, is still an element
features: [jsx, types-as-comments]
---*/

const createElement = (tag: unknown) => tag;
const id = <T,>(t: T) => t;

test("a variable's, a destructuring's and a definite variable's annotation", () => {
  let f: <T>(t: T) => T = id;
  const { a }: { a: <T>(t: T) => T } = { a: id };
  const [b]: [<T>(t: T) => T] = [id];
  let c!: <T>(t: T) => T;
  c = id;
  let u: string | (<T>(t: T) => T) = id;
  expect([f(1), a(2), b(3), c(4), (u as typeof id)(5)]).toEqual([1, 2, 3, 4, 5]);
});

test("the annotation of a declaration's later names", () => {
  let q = 1, f: <T>(t: T) => T = id;
  const r = 2, { a }: { a: <T>(t: T) => T } = { a: id };
  expect([q, r, f(3), a(4)]).toEqual([1, 2, 3, 4]);
});

test("a using declaration's annotation", () => {
  let out: unknown;
  {
    using r: { f: <T>(t: T) => T; [Symbol.dispose](): void } = { f: id, [Symbol.dispose]() {} };
    out = r.f(1);
  }
  expect(out).toBe(1);
});

test("a parameter's and a return type's annotation", () => {
  const g = (h: <T>(t: T) => T, i?: <T>(t: T) => T) => h(i ? 1 : 2);
  const r = (): <T>(t: T) => T => id;
  class K {
    m(h: <T>(t: T) => T): <T>(t: T) => T {
      return h;
    }
  }
  const o = {
    m(): <T>(t: T) => T {
      return id;
    },
    a: (): <T>(t: T) => T => id,
  };
  const isFn = (x: unknown): x is <T>(t: T) => T => typeof x === "function";
  expect([g(id), r()(3), new K().m(id)(4), o.m()(5), o.a()(6), isFn(id)]).toEqual([2, 3, 4, 5, 6, true]);
});

test("a class field's annotation, optional, definite, static and private", () => {
  class K {
    f: <T>(t: T) => T = id;
    g?: <T>(t: T) => T = id;
    h!: <T>(t: T) => T;
    static s: <T>(t: T) => T = id;
    #p: <T>(t: T) => T = id;
    p() {
      return this.#p(5);
    }
  }
  const k = new K();
  k.h = id;
  expect([k.f(1), k.g!(2), k.h(3), K.s(4), k.p()]).toEqual([1, 2, 3, 4, 5]);
});

test("in a type's constraint, a tuple's label and a mapped type", () => {
  type P = [f: <T>(t: T) => T];
  type M<X> = { -readonly [K in keyof X]-?: <T>(t: T) => T };
  const f = <T extends { m: <U>(u: U) => U }>(t: T) => t.m(7);
  class K {
    m<T extends { m: <U>(u: U) => U }>(t: T) {
      return t.m(8);
    }
  }
  const p: P = [id];
  const m: M<{ a: 1 }> = { a: id };
  expect([p[0](6), f({ m: id }), new K().m({ m: id }), m.a(9)]).toEqual([6, 7, 8, 9]);
});

test("an element after an annotation, or after a colon that is no annotation's, is an element", () => {
  const ok = true;
  const f = (a?: number, b = ok ? <b /> : 1): unknown => <i />;
  class K {
    x: unknown = <u />;
  }
  const o = { a: <em />, [ok ? "b" : "c"]: <s /> };
  let label = "";
  switch (1) {
    case ok ? 1 : 2:
      label = <p /> as string;
  }
  expect([f(), new K().x, o.a, o.b, label]).toEqual(["i", "u", "em", "s", "p"]);
});
