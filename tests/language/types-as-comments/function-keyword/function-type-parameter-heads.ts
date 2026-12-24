/*---
description: Regular expressions in function default parameters and after function bodies stay regular expressions
features: [types-as-comments]
---*/

describe("regular expressions around function heads", () => {
  test("a regular expression in a function's default parameter runs", () => {
    function match<T extends RegExp>(pattern: T = /x/ as T): boolean {
      return pattern.test("x");
    }
    expect(match()).toBe(true);
  });

  test("a regular expression on the line after a function's body runs", () => {
    let afterBody = false;
    function identity<T>(v: T): T {
      return v;
    }
    /x/.test("x") && (afterBody = true);
    expect(identity(1)).toBe(1);
    expect(afterBody).toBe(true);
  });

  test("generic function expressions of all four kinds parse and run", async () => {
    const plain = function <T>(v: T): T {
      return v;
    };
    const gen = function* <T>(v: T) {
      yield v;
    };
    const asyncFn = async function <T>(v: T): Promise<T> {
      return v;
    };
    const asyncGen = async function* <T>(v: T) {
      yield v;
    };

    expect(plain(1)).toBe(1);
    expect(gen(2).next().value).toBe(2);
    expect(await asyncFn(3)).toBe(3);
    expect((await asyncGen(4).next()).value).toBe(4);
  });

  test("a function declaration's nested lists that end in >> or >>> run", async () => {
    interface Wrap<T> { value: T }
    function declTwo<T extends Wrap<string>>(v: T): T {
      return v;
    }
    function declThree<T extends Wrap<Wrap<number>>>(v: T): T {
      return v;
    }
    function declDefault<T = Wrap<string>>(v: T): T {
      return v;
    }
    function* genDecl<T extends Wrap<string>>(v: T) {
      yield v;
    }
    async function asyncDecl<T extends Wrap<Wrap<number>>>(v: T): Promise<T> {
      return v;
    }
    async function* asyncGenDecl<T = Wrap<string>>(v: T) {
      yield v;
    }

    const w = { value: "x" };
    const ww = { value: { value: 9 } };
    expect(declTwo(w)).toBe(w);
    expect(declThree(ww)).toBe(ww);
    expect(declDefault(w)).toBe(w);
    expect(genDecl(w).next().value).toBe(w);
    expect(await asyncDecl(ww)).toBe(ww);
    expect((await asyncGenDecl(w).next()).value).toBe(w);
  });

  test("a function expression's nested lists that end in >> or >>> run", async () => {
    interface Wrap<T> { value: T }
    const exprTwo = function <T extends Wrap<string>>(v: T): T {
      return v;
    };
    const exprGen = function* <T extends Wrap<Wrap<number>>>(v: T) {
      yield v;
    };
    const exprAsync = async function <T = Wrap<string>>(v: T): Promise<T> {
      return v;
    };
    const exprAsyncGen = async function* <T extends Wrap<string>>(v: T) {
      yield v;
    };

    const w = { value: "x" };
    const ww = { value: { value: 9 } };
    expect(exprTwo(w)).toBe(w);
    expect(exprGen(ww).next().value).toBe(ww);
    expect(await exprAsync(w)).toBe(w);
    expect((await exprAsyncGen(w).next()).value).toBe(w);
  });
});
