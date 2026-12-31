/*---
description: >
  After `a ? (b) :` a scan ahead cannot tell a return type from the other
  branch before the arrow function's body ends. Where a `/` follows an `await`
  or a `yield`, or a type argument list, it reads on to find out, so a name in
  a return type divides and an operator in the branch takes a regular
  expression (#3823).
features: [types-as-comments]
---*/

const f = (x) => x;
const a = 4;
const b = 2;
const c = 1;
const async = (x) => x;

describe("a `/` after `a ? (b) :` in a scan ahead", () => {
  test("divides after await in a return type", async () => {
    const run = async () => {
      const g = (p = a ? (b): { [await / 2]: 1 } => ({ n: 1 }) : 2) => p;
      const h = (p = a ? (b): [{ [f(await / 2)]: 1 }] => { return 1; } : 2, q = 3) => q;
      const k = (p = a ? async (b): f<{ [await / 2]: 1 }> => await 1 : 2) => p;
      const l = (p = a ? (b): (c: { [await / 2]: 1 }) => { [await / 2]: 1 } => (c) => ({ n: c }) : 2) => p;
      const m = (p = a ? (b): { [a < b >> 1]: 1, [await / 2]: 1 } => ({ n: 1 }) : 2, q = 5) => q;
      return [g()(), h(), await k()(), l()()(2), m()];
    };
    expect(await run()).toEqual([{ n: 1 }, 3, 1, { n: 2 }, 5]);
  });

  test("divides after yield in a return type", () => {
    const o = {
      *m() {
        const g = (p = a ? (b): { [yield / 2]: 1 } => ({ n: 1 }) : 2) => p;
        yield g()();
      },
    };
    expect([...o.m()]).toEqual([{ n: 1 }]);
  });

  test("divides after a type argument list in a return type", () => {
    const g = (p = a ? (b): { [a<b> / 2]: 1 } => ({ n: 1 }) : 2) => p;
    const h = (p = a ? (b): { [f<(x = 1) => T, U>(1)]: 1 } => 1 : 2, q = 3) => q;
    expect([g()(), h()]).toEqual([{ n: 1 }, 3]);
  });

  test("takes a template in a return type", () => {
    const g = a ? (x): { [`${a}`]: 1 } => ({ n: x }) : 1;
    const h = (p = a ? (x): { [f(`${a / b}-${c}`)]: 1 } => ({ n: x }) : 1) => p;
    expect([g(3), h()(4)]).toEqual([{ n: 3 }, { n: 4 }]);
  });

  test("follows conditionals in one another", async () => {
    const run = async () => {
      const g = (p = a ? c ? (b): { [await / 2]: 1 } => ({ n: 1 }) : 2 : 3) => p;
      const h = (p = a ? (b): { [await / 2]: 1 } => c ? (d): { [await / 3]: 1 } => ({ n: 5 }) : 2 : 3) => p;
      return [g()(), h()()()];
    };
    expect(await run()).toEqual([{ n: 1 }, { n: 5 }]);
  });

  test("reads a branch after an arrow function in a nested conditional", async () => {
    const run = async () => {
      const g = [a ? c ? (b): any => 1 : [await /[)]/g] : 2];
      const h = [a ? 0 ? (b): any => 1 : 2 : [await /[)]/g]];
      const k = [a ? 0 ? (b): { [await / 2]: 1 } => 1 : [(await /[)]/g).source] : [await /[)]/g]];
      const l = (p = a ? 0 ? (b): any => 1 : { [a < b > /[)]/.lastIndex]: 1 } : 2, q = 3) => p;
      return [typeof g[0], h, k, l()];
    };
    expect(await run()).toEqual(["function", [2], [["[)]"]], { false: 1 }]);
  });

  test("divides after await in a call's type arguments", async () => {
    const run = async () => {
      const g = (p = a ? (b) : f<{ [await / 2 / c]: 1 }>(1)) => p;
      const h = (p = 0 ? (b) : f<[c, { [f(await / 2 / c)]: 1 }]>(5), q = 3) => p;
      const k = (p = 0 ? (b) : c < f<{ [await / 2 / c]: 1 }>(5)) => p;
      const l = (p = 0 ? (b) : f<{ [a<b> / 2 / c]: 1 }>(6)) => p;
      return [g(), h(), k(), l()];
    };
    expect(await run()).toEqual([2, 5, true, 6]);
  });

  test("starts a regular expression after await in the other branch", async () => {
    const run = async () => [
      (a ? (b) : [await /[)]/g]),
      (0 ? (b) : [(await /[)]/g).source]),
      (0 ? (b) : f({ k: await /[)]/g }).k.source),
      (0 ? (b) : [a < b > /[)]/.lastIndex]),
    ];
    expect(await run()).toEqual([2, ["[)]"], "[)]", [false]]);
  });

  test("divides in the return types of async arrow functions in each other's bodies", async () => {
    const run = async () => {
      const g = (p = a ? async (b): any => a ? async (b): any => a ? async (b): Promise<{ [await / 2]: 1 }> => 1 : 2 : 3 : 4) => p;
      const h = (p = a ? async (b): Promise<{ [await / 2]: 1 }> => a ? async (b): Promise<{ [await / 2]: 1 }> => a ? async (b): Promise<{ [await / 2]: 1 }> => 5 : 6 : 7 : 8) => p;
      const k = (p = a ? async (b): any => 0 ? async (b) : [await /[)]/g] : 2) => p;
      return [typeof g(), typeof h(), await k()()];
    };
    const [g, h, k] = await run();
    expect([g, h, k[0].source]).toEqual(["function", "function", "[)]"]);
  });

  test("divides in a return type after conditionals whose other branch is an arrow function", () => {
    const g = (p = 0 ? (b) : x => a ? (b): { [a<b> / 2]: 1 } => ({ k: 1 }) : 2) => p;
    const h = (p = [0 ? (b) : x => x, a ? (b): { [a<b> / 2]: 1 } => ({ k: 2 }) : 3]) => p;
    const k = (p = a ? (b): any => 0 ? (b) : x => a ? (b): { [a<b> / 2]: 1 } => ({ k: x }) : 4 : 5) => p;
    let v: { [a ? (b) : x => a ? (b): { [await / 2]: 1 } => 1 : 2]: 1 } = 1;
    const run = async () => {
      const l = (p = 0 ? (b): { [await / 2]: 1 } => 1 : f<[b, [{ [f(await / 2 / c)]: 1 }]]>(6)) => p;
      const m = (p = a ? c ? (b): { [await / 2]: 1 } => 7 : f<b, [{ [f(await / 2 / c)]: 1 }]>(1) : f<b, [{ [f(await / 2 / c)]: 1 }]>(1)) => p;
      return [l(), m()()];
    };
    expect([g()(1)(2), h()[1](1), k()(1)(3)(1), v]).toEqual([{ k: 1 }, { k: 2 }, { k: 3 }, 1]);
    return run().then((values) => expect(values).toEqual([6, 7]));
  });

  test("tells an async arrow function's return type from a call", async () => {
    const run = async () => {
      const g = (p = a ? async (x) : b => await / 2) => p;
      const h = (p = a ? async (x): any => await /[)]/g : 2) => p;
      const k = (p = a ? async (x): any => [await /[)]/g] : 2) => p;
      return [g, (await h()()).source, (await k()())[0].source].slice(1);
    };
    let v: { [a ? async (x) : b => await / 2]: 1 } = 1;
    let w: { [a ? async (x) : (b) => [await / 2]]: 1 } = 2;
    let x: { [a ? async (x): any => await /[)]/g : 1]: 1 } = 3;
    expect(await run()).toEqual(["[)]", "[)]"]);
    expect([v, w, x]).toEqual([1, 2, 3]);
  });

  test("divides in a return type after a '>' written together with a '=' or a '>'", () => {
    const g = (p = c ? (b): (x: A<B>= 1) => { [a<b> / 2]: 1 } => f : 2) => p;
    const h = (p = c ? (b): (x: A<B>= /[)]/, y: A<A<B>>= `${1}`) => { [f<A<B>>(1) / 2]: 1 } => f : 4) => p;
    const k = (p = c ? (b): { [a as A<A<B>>>= a<b> / 2]: 1 } => ({ k: 5 }) : 6) => p;
    const l = (p = c ? (b) : (x: A<B>= 1) => a<b> /2/g) => p;
    expect([g()(1)(2), h()(1)(3), k()(1), l()]).toEqual([2, 3, { k: 5 }, 2]);
  });

  test("reads on past a return type whose '>' is written together with the '=>'", async () => {
    const g = (p = a ? (b): (y: any) => A<B>=> ({ k: f(1 as { [f(a<b> / 2)]: 1 }) }) : 2) => p;
    const h = (p = a ? (b): (y: any) => A<B>=> (a ? (x): { [a<b> / 2]: 1 } => x : 3) : 2) => p;
    const run = async () => (a ? async (b): (y: any) => A<B>=> [(await /[)]/g).source] : 2);
    expect([g()(1), h()(1)(4), await (await run())(1)]).toEqual([{ k: 1 }, 4, ["[)]"]]);
  });

  test("reads a template in the body of an arrow function that may be async to its end", async () => {
    const g = (p = a ? async (x): any => `${1, (await /[)]/g).source}` : 2) => p;
    const h = (p = a ? async (x): any => `${y => 1, a ? 1 : 2, `${3, [(await /[)]/g).source]}`}${4, (await /[(]/g).source}` : 2) => p;
    let v: { [a ? async (x) : b => `${await / 2}`]: 1 } = 1;
    let w: { [a ? async (x) : b => `${1, await / 2}${y => 1, `${2, [await / 2]}`}`]: 1 } = 2;
    let x: { [a ? async (x): any => `${1, a ? (y) : 2, await /[)]/g}` : 1]: 1 } = 3;
    expect([await g()(), await h()()]).toEqual(["[)]", "[)][(]"]);
    expect([v, w, x]).toEqual([1, 2, 3]);
  });

  test("divides after await where a later '/' would end a regular expression", () => {
    let v: { [f((a ? async (x) : b => await / 2), (c ? 4 / 3 : 1))]: 1 } = 1;
    let w: { [f(a ? `${`${(a ? async (x) : b => (await / 2))}`}/ 3):` : 2)]: 1 } = 2;
    let x: { [f(a ? `${((a ? async (x) : b => `${await / c}`) / 3)}` : 2)]: 1 } = 3;
    let y: { [f(`${(a ? async (x) : b => (await / c) ? (a / 3) : (3))}`)]: 1 } = 4;
    let z: { [f((a ? async (x) : b => (await / c) ? (a ? /]/ : 1) : 2))]: 1 } = 5;
    expect([v, w, x, y, z]).toEqual([1, 2, 3, 4, 5]);
  });

  test("reads a key with an indexed access type in it that a look has read before", async () => {
    // The look at the outer `:` steps over the inner key, whose brackets it has
    // to pair up first: it took the pairs of the read before it.
    const g = async () => a ? (b): T => a ? (b): { [a ? (b): { x: 1 }[{ [c]: 1 }] => 1 : 2]: 1 } => 3 : 4 : 5;
    const h = async () => a ? (b): T => a ? (b): { [a ? (b): { x: 1 }[{ [a < b]: 1 }] => 1 : 2]: 1 } => 6 : 7 : 8;
    expect([(await g())()(), (await h())()()]).toEqual([3, 6]);
  });
});
