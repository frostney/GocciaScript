/*---
description: >
  TypeScript reads a type outside the function around it, so `await` and
  `yield` are names in a type's computed keys and defaults and a `/` after one
  divides, in an async function, a generator or module code, and in a scan
  ahead over them. A function inside the type makes each an operator again.
features: [types-as-comments]
---*/

describe("await and yield in a type", () => {
  test("yield is a name in the types of a generator", () => {
    const o = {
      *m(p: { [f(yield / 2)]: 1 }): { [f(yield / 2)]: 1 } {
        const x: { [f(yield / 2)]: 1 } = 1;
        const y: (q = f(yield / 2)) => T = () => 2;
        yield x + y();
        return p as { [f(yield / 2)]: 1 };
      },
    };
    expect([...o.m(4)]).toEqual([3]);
  });

  test("await is a name in the types of an async function", async () => {
    const o = {
      async m(p: { [f(await / 2)]: 1 }) {
        const x: { [f(await / 2)]: 1 } = 1;
        return (await x) + (p as { [f(await / 2)]: 1 });
      },
    };
    expect(await o.m(4)).toBe(5);
  });

  test("a scan ahead over them reads the same", () => {
    const f = (o = {
      *m(p: { [g(yield / 2)]: 1 }): { [g(yield / 2)]: 1 } {
        const x: { [yield / 2]: 1 } = 1;
        type X = { [g(yield / 2)]: 1 };
        interface I { a: { [g(yield / 2)]: X }; m(b = yield / 2): X }
        class K extends C<{ [g(yield / 2)]: 1 }> {}
        yield x as { [g(yield / 2)]: 1 };
        yield /[)]/.source;
      },
    }) => [...o.m(4)];
    const C = class {};
    expect(f()).toEqual([1, "[)]"]);
    const h = (p: { [g(await / 2)]: 1 } = 3) => p;
    expect(h()).toBe(3);
    const k = (p = 4 as unknown as <U>({ [g(await / 2)]: z }: any) => U) => p;
    expect(k()).toBe(4);
  });

  test("await before a function or a class on its line is the operator", () => {
    let v: { [f(await function () {} / 2)]: 1 } = 1;
    let w: { [await class {} / 2]: 1 } = 2;

    expect(v + w).toBe(3);
  });

  test("a function in the type makes each an operator", () => {
    let v: { [async () => await /[)]/.x]: 1 } = 1;
    let w: { [f({ *m() { yield /[)]/; } })]: 1 } = 2;
    let x: { [f(async () => { await /[}]/; })]: 1 } = 3;
    type X = { [async () => await /[)]/.x]: 1 };
    expect(v + w + x).toBe(6);
  });
});
