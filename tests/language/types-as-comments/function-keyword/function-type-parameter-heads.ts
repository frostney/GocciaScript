/*---
description: Regular expressions in function default parameters and after function bodies stay regular expressions
features: [types-as-comments]
---*/

describe("regular expressions around function heads", () => {
  test("a regular expression in a function default parameter and after a function body runs", () => {
    function match<T extends RegExp>(pattern: T = /x/ as T): boolean {
      return pattern.test("x");
    }
    let afterBody = false;
    /x/.test("x") && (afterBody = true);
    expect(match()).toBe(true);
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
});
