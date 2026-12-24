/*---
description: >
  In a detected Script, await outside async code is a name, and what follows it
  goes on with an expression, a declaration or a loop head wherever it can. Only
  an await that can be nothing but the operator is refused.
features: [async-await]
---*/

const callable = (...args) => ["called", ...args];
const box = { value: 7 };

describe("await as a name before what could be its operand", () => {
  test("is called, indexed and used as a template tag", () => {
    const call = (await) => await (1);
    const index = (await) => await [0];
    const tag = (await) => await `text`[0];
    expect(call(callable)).toEqual(["called", 1]);
    expect(index(["first"])).toBe("first");
    expect(tag(([text]) => [text])).toBe("text");
  });

  test("is added to and subtracted from", () => {
    const signs = (await) => [await + 1, await - 1];
    expect(signs(5)).toEqual([6, 4]);
  });

  test("is divided, twice and in an assignment too", () => {
    const divided = (await) => await / 2;
    const twice = (await) => await / 6 / 2;
    const assigned = (await) => {
      await /= 4;
      return await;
    };
    expect(divided(12)).toBe(6);
    expect(twice(12)).toBe(1);
    expect(assigned(12)).toBe(3);
  });

  test("ends a template's substitution", () => {
    const text = (await) => `a${await}b${await}c`;
    expect(text(1)).toBe("a1b1c");
  });

  test("ends its line before a call, a literal and a declaration", () => {
    const lines = (await) => {
      const seen = [];
      await
      seen.push(await);
      await
      1;
      await
      class Local {}
      seen.push(typeof Local);
      return seen;
    };
    expect(lines(5)).toEqual([5, "function"]);
  });

  test("is the left operand of in and instanceof", () => {
    const operators = (await) => ["value" in await, await instanceof Object, await in { x: 1 }];
    expect(operators(box)).toEqual([true, true, false]);
  });

  test("takes a type assertion and a non-null assertion", () => {
    const asserted = (await) => [await as any, await satisfies any, await!.value];
    expect(asserted(box)).toEqual([box, box, 7]);
  });

  test("is a class heritage before the class body", () => {
    const extend = (await) => {
      class Derived extends await {}
      return new Derived();
    };
    class Base {}
    expect(extend(Base) instanceof Base).toBe(true);
  });

  test("is the target of a for...of loop", () => {
    const target = (await) => {
      for (await of [1, 2]) {}
      return await;
    };
    expect(target(0)).toBe(2);
  });

  test("is the parameter of an arrow function", () => {
    const identity = await => await;
    expect(identity(3)).toBe(3);
  });
});
