/*---
description: Commas, braces and arrows inside type syntax end nothing for a scan ahead of the parse, so a / after an interface's body, await and yield is read as the parse reads it
features: [types-as-comments, arrow-function, default-parameters, async-functions, generators]
---*/

describe("a regular expression after an interface's body, inside an arrow function's parameter default", () => {
  test("a head with a comma in its type parameters or its extends list", () => {
    interface A { x: 1 }
    interface B { y: 1 }
    const f = (a = () => {
      let n = 0;
      interface P<A, B> { a: 1 } /[}]/.test("}") && n++;
      interface Q<A, B> { a: 1 } !/[}]/.test("}") || n++;
      interface R extends Map<string, number> { a: 1 } !/[}]/.test("}") || n++;
      interface S extends A, B { a: 1 } /[}]/.test("}") && n++;
      interface T<A = { x: 1 }, B = [1, 2]> extends Map<A, B>, Set<{ y: 1 }> { a: 1 } /[}]/.test("}") && n++;
      return n;
    }) => a;

    expect(f()()).toBe(5);
  });
});

describe("a regular expression after await and yield next to type syntax, inside an arrow function's parameter default", () => {
  const S = '[")`}]';

  test("after a variable whose type is a function type", async () => {
    const f = (a = async () => { const k: () => any = await /[")`}]/ ? () => 5 : null; return k; }) => a;
    const g = (a = async () => { let k: (x: { a: 1 }, y: [1, 2]) => void, m = await /[")`}]/.source; return m; }) => a;

    expect((await f()())()).toBe(5);
    expect(await g()()).toBe(S);
  });

  test("in async methods and generators with type parameters or a return type", async () => {
    const f = (a = {
      async m(): Promise<Map<string, any>> { return await (/[")`}]/.source as any); },
      async n(): Promise<{ ok: any }> { return await /[")`}]/.source as any; },
      async o<A, B>() { return await /[")`}]/.source; },
      *p(): Generator<any, any> { yield /[")`}]/.source; },
      *q<A, B>() { yield /[")`}]/.source; },
      async *r<A, B>(): AsyncGenerator<{ a: 1, b: 2 }, () => void> { yield await /[")`}]/.source as any; },
    }) => a;
    const o = f();

    expect([await o.m(), await o.n(), await o.o()]).toEqual([S, S, S]);
    expect([o.p().next().value, o.q().next().value, (await o.r().next()).value]).toEqual([S, S, S]);
  });

  test("in async arrow functions with type parameters or a return type", async () => {
    const f = (a = async (): Promise<{ ok: any }> => { return await /[")`}]/.source as any; }) => a;
    const g = (a = async <A, B>() => { return await /[")`}]/.source; }) => a;
    const h = (a = async <A, B>(x?: A): Promise<Map<A, B>> => await /[")`}]/.source as any) => a;

    expect([await f()(), await g()(), await h()()]).toEqual([S, S, S]);
  });

  test("in a class with an overload, optional members and typed fields", async () => {
    const f = (a = class {
      x?: number;
      y: { a: 1, b: 2 };
      z: () => any = async () => await /[")`}]/.source;
      m(): void;
      m(): void { if (1) /[")`}]/.test(S); }
      async n(p?, q: string = ""): Promise<{ a: string, b: number }> { return await /[")`}]/.source as any; }
    }) => a;
    const o = new (f())();

    expect([await o.n(), await o.z()]).toEqual([S, S]);
  });
});

describe("a regular expression in the body of a return-typed arrow function in a conditional", () => {
  const c = 1, S = '[")`}]';

  test("after a statement's head", () => {
    const f = c ? (p): number => { let n = 0; if (1) /[}]/.test("}") && n++; return n; } : 0;

    expect((f as any)(1)).toBe(1);
  });

  test("after await in an async one, on its own and inside a parameter default", async () => {
    const f = c ? async (x): Promise<any> => await /[")`}]/.source : 0;
    const g = (a = c ? async (x): Promise<any> => await /[")`}]/.source : 0) => a;
    const h = (a = c ? async (x): Promise<any> => { return await /[")`}]/.source; } : 0) => a;
    const k = (a = c ? async <T,>(x: T): Promise<any> => { return await /[")`}]/.source; } : 0) => a;
    const m = (a = () => c ? async (x): Promise<any> => await /[")`}]/.source : 0) => a;

    expect(await (f as any)(1)).toBe(S);
    expect(await (g() as any)(1)).toBe(S);
    expect(await (h() as any)(1)).toBe(S);
    expect(await (k() as any)(1)).toBe(S);
    expect(await (m()() as any)(1)).toBe(S);
  });
});
