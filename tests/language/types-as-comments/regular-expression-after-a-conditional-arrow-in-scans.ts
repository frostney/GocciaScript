/*---
description: The scan for a parameter's end reads the '/' after `await` as a regular expression's start behind a conditional whose first branch is an arrow function with a return type, whatever that type holds
features: [types-as-comments, arrow-functions, async-await, regexp]
---*/

// `c ? (x): T => x : y` and `c ? (x) : T => x` differ only after the `:`, so
// the scan has to find where the type ends to know that the last branch is in
// the async arrow function around the conditional, where `await` is an
// operator. The regular expression holds the bracket that would end the scan.
describe("await and a regular expression after a conditional's arrow function in an async one", () => {
  const read = async (f: any) => [typeof (await f(true)), await f(false)];
  const both = ["function", "[)}\\]]"];

  test("whose return type is a function type", async () => {
    const f = (p = [
      async (c: any) => c ? (x: any): (a: any) => void => x : (await /[)}\]]/).source,
      async (c: any) => c ? (x: any): (a: any) => any => x : await /[)}\]]/.source,
      async (c: any) => c ? (x: any): (a: any) => (b: any) => any => x : await /[)}\]]/.source,
      async (c: any) => c ? (x: any): new (a: any) => any => x : await /[)}\]]/.source,
      async (c: any) => c ? async (x: any): (a: any) => any => await /[(]/ : await /[)}\]]/.source,
      async (c: any) => c ? (x: any): (a: any) => any => { return x; } : await /[)}\]]/.source,
    ]) => p;

    for (const g of f()) expect(await read(g)).toEqual(both);
  });

  test("whose return type has type arguments", async () => {
    const f = (p = [
      async (c: any) => c ? (x: any): Map<any, any> => x : await /[)}\]]/.source,
      async (c: any) => c ? (x: any): Map<any, (z = (v: any) => 1) => void> => x : await /[)}\]]/.source,
      async (c: any) => c ? (x: any): (a: any) => Map<any, any> => x : await /[)}\]]/.source,
      async (c: any) => c ? (x: any): (a: any) => Map<any, (z = 1) => any> | any => x : await /[)}\]]/.source,
    ]) => p;

    for (const g of f()) expect(await read(g)).toEqual(both);
  });

  test("whose return type is a conditional type", async () => {
    const f = (p = [
      async (c: any) => c ? (x: any): any extends string ? 1 : 2 => x : await /[)}\]]/.source,
      async (c: any) => c ? async (x: any): any extends string ? (1) : any => await /[(]/ : await /[)}\]]/.source,
      async (c: any) => c ? (x: any): (a: any) => any extends (b: any) => any ? 1 : 2 => x : await /[)}\]]/.source,
      async (c: any) => c ? (x: any): Map<any extends string ? 1 : 2, any> => x : await /[)}\]]/.source,
    ]) => p;

    for (const g of f()) expect(await read(g)).toEqual(both);
  });

  test("whose body holds another", async () => {
    const f = (p = [
      async (c: any) => c ? (x: any): (a: any) => any => c ? (z: any): (b: any) => any => z : 1 : await /[)}\]]/.source,
      async (c: any) => c ? (x: any): (a: any) => any => (z: any): any => z : await /[)}\]]/.source,
      async (c: any) => c ? c ? (x: any): (a: any) => any => x : 1 : await /[)}\]]/.source,
    ]) => p;

    for (const g of f()) expect(await read(g)).toEqual(both);
  });

  test("in the branch after a group", async () => {
    const f = (p = [
      async (c: any) => c ? (x: any) => 1 : c ? (1) : async (): Promise<string> => 1,
      async (c: any) => !c ? (c) : c ? async (x: any): Promise<any> => await /[(]/ : 1,
    ]) => p;
    const g = (p = async (c: any) => c ? (1) : (a: any): 1 => c ? 2 : async (): Promise<any> => await /[)}\]]/) => p;

    expect(typeof (await f()[0](true))).toBe("function");
    expect((await (await f()[1](true))()).source).toBe("[(]");
    expect((await (await g()(false))(0)()).source).toBe("[)}\\]]");
  });

  test("in a case", () => {
    const f = (p = (c: any) => {
      switch (c) {
        case c ? (x: any): (y: any) => any => x : class {} / 2: return 1;
        case (c.d): { return /[)}\]]/.source; }
      }
      return 2;
    }) => p;

    expect(f()(1)).toBe(2);
  });
});

// The same with no bracket around the arrow function: the scan then starts
// with it.
describe("await and a regular expression in an arrow function that is a parameter's whole default", () => {
  test("after a return type with type arguments", async () => {
    const f = (p = (a: any) => async (): Promise<any> => (await /[)}\]]/).source) => p;
    const g = (p = (a: any) => async (): Promise<Map<any, any>> => await /[)}\]]/) => p;

    expect(await f()(1)()).toBe("[)}\\]]");
    expect((await g()(1)()).source).toBe("[)}\\]]");
  });

  test("behind an arrow function's return type that holds a function type with an object type", async () => {
    const f = (p = async (c: any) => c ? async (x: any): Promise<() => { a: 1, b: 2 }> => x : (await /[)}\]]/).source) => p;
    const g = (p = async (c: any) => c ? (x: any): Map<() => {}, any> => x : (await /[)}\]]/).source) => p;

    expect(await f()(false)).toBe("[)}\\]]");
    expect(await g()(false)).toBe("[)}\\]]");
  });
});

describe("await and a regular expression in the branch of a conditional", () => {
  test("in the body of an arrow function after another's return type", async () => {
    const f = (c: any) => c ? (x: any): any => async (): Promise<any> => await /[)}\]]/ : 0;
    const g = (p = (c: any) => c ? (x: any): Map<(a: any) => 1, any> => async (): Promise<any> => [await /[)}\]]/] : 0) => p;

    expect((await f(true)(1)()).source).toBe("[)}\\]]");
    expect(((await g()(true)(1)())[0]).source).toBe("[)}\\]]");
  });

  test("after conditionals in arrow functions of another kind", async () => {
    const f = (c: any) => c ? async (d: any) => d ? (x: any) => x ? async (): Promise<any> => 1 : 2 : [await /[)}\]]/] : 0;
    const g = (p = (c: any) => c ? async (d: any): Promise<any> => d ? (): Map<any, any> => 2 ? ({}) : (x: any) => x ? () => 1 : 2 : [await {} / 2, d ? (c) : /[)}\]]/] : 2) => p;

    expect((await f(true)(false))[0].source).toBe("[)}\\]]");
    expect((await g()(true)(false))[1].source).toBe("[)}\\]]");
  });

  test("in the body of an arrow function with a parameter default", async () => {
    const f = (c: any) => c ? (p = c ? (1) : async (x = 2) => (await /[)}\]]/).source) => p : 0;

    expect(f(true)()).toBe(1);
    expect(f(true)(() => 3)()).toBe(3);
  });
});
