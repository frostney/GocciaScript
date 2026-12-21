/*---
description: A statement that starts with yield reads a regular expression in a function* declaration, and yield stays a name that divides where it is an identifier
features: [generators, async-generators, compat-function, compat-non-strict-mode]
---*/

describe("statement-leading yield in function* declarations and as a name in non-strict code", () => {
  test("yields a regular expression literal in a function* declaration", () => {
    function* gen() {
      yield /func-decl/g;
    }
    const { value } = gen().next();
    expect(value).toBeInstanceOf(RegExp);
    expect(value.source).toBe("func-decl");
    expect(value.flags).toBe("g");
  });

  test("yields a regular expression literal in an async function* declaration", async () => {
    async function* gen() {
      yield /async-func-decl/i;
    }
    const { value } = await gen().next();
    expect(value).toBeInstanceOf(RegExp);
    expect(value.source).toBe("async-func-decl");
    expect(value.flags).toBe("i");
  });

  test("yield divided by a number remains division outside a generator in non-strict code", () => {
    let yield = 20;
    let divisor = 0;
    yield / (divisor = 4);
    expect(divisor).toBe(4);
    expect(yield / 2).toBe(10);
  });

  test("yield compound division assignment remains valid outside a generator in non-strict code", () => {
    let yield = 20;
    yield /= 2;
    expect(yield).toBe(10);
  });

  test("yields a regular expression literal after a nested non-generator function inside a generator", () => {
    function* gen() {
      function inner() {
        return 1;
      }
      yield /after-nested/;
      return inner();
    }
    const iter = gen();
    expect(iter.next().value.source).toBe("after-nested");
    expect(iter.next()).toEqual({ value: 1, done: true });
  });

  test("yield as a name works in a plain function nested inside a generator", () => {
    function* gen() {
      function inner() {
        let yield = 12;
        let seen = 0;
        yield / (seen = 3);
        return [yield / 2, seen];
      }
      return inner();
    }
    expect(gen().next()).toEqual({ value: [6, 3], done: true });
  });

  test("yield as a name works in an arrow function nested inside a generator", () => {
    function* gen() {
      const inner = () => {
        let yield = 12;
        let seen = 0;
        yield / (seen = 3);
        return [yield / 2, seen];
      };
      return inner();
    }
    expect(gen().next()).toEqual({ value: [6, 3], done: true });
  });
});
