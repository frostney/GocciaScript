/*---
description: A '/' after type arguments or an asserted type divides inside brackets and templates in arrow parameter defaults, patterns, and computed keys in types
features: [types-as-comments, arrow-function, default-parameters, destructuring]
---*/

describe("a / after type syntax inside brackets the parser looks ahead over", () => {
  const x = 6;
  const yes = true;
  const async = 5;
  const id = (value: unknown) => value;

  class Box<T, U = T> {
    item?: T;
    other?: U;

    valueOf(): number {
      return 8;
    }
  }

  describe("in an arrow parameter's default", () => {
    test("divides after a new expression's type arguments in parentheses", () => {
      expect(((p = (new Box<number> / 2)) => p)()).toBe(4);
      expect(((p = ((new Box<Map<string, number>> / 2))) => p)()).toBe(4);
      expect(((p = (new Box<number, string> / 2), q = 1) => [p, q])()).toEqual([4, 1]);
    });

    test("divides after an asserted type in parentheses", () => {
      expect(((p = (x as Array<number> / 2)) => p)()).toBe(3);
      expect(((p = (x satisfies Array<number> / 2)) => p)()).toBe(3);
      expect(((p = (x as { a: string; b?: number } / 2)) => p)()).toBe(3);
    });

    test("divides in an array, an object, a call and a template", () => {
      expect(((p = [new Box<number> / 2, 1]) => p)()).toEqual([4, 1]);
      expect(((p = { a: x as Array<number> / 2 }) => p.a)()).toBe(3);
      expect(((p = id(new Box<number> / 2)) => p)()).toBe(4);
      expect(((p = `${new Box<number> / 2}`) => p)()).toBe("4");
      expect(((p = `a${`b${x as Array<number> / 2}c`}d${1 / 1}`) => p)()).toBe("ab3cd1");
    });

    test("divides in a branch of a conditional", () => {
      expect(((p = yes ? (new Box<number> / 2) : 1) => p)()).toBe(4);
      expect(((p = yes ? (q): number => (new Box<number> / q) : id) => p)()(4)).toBe(2);
      expect(((p = yes ? [`${new Box<number> / 2}`] : 1) => p)()).toEqual(["4"]);
    });

    test("divides in the default of a nested arrow function", () => {
      expect(((p = ((q = new Box<number> / 2) => q)()) => p)()).toBe(4);
      expect(((p = ((q = (new Box<number> / 2)) => q)()) => p)()).toBe(4);
    });

    test("divides in a value compared with a name called async", () => {
      expect(((p = async < (new Box<number> / 2)) => p)()).toBe(false);
      expect(((p = async < (new Box<number> / 1)) => p)()).toBe(true);
    });

    test("divides in an async arrow's default", async () => {
      expect(await (async (p = (new Box<number> / 2)) => p)()).toBe(4);
    });

    test("starts a regular expression after a type where no operand ended", () => {
      expect(((p = [new Box<number>(), /[)\]}]/.source]) => p[1])()).toBe("[)\\]}]");
      expect(((p = (new Box<number> / 2, /[)\]}]/.source)) => p)()).toBe("[)\\]}]");
    });
  });

  describe("in a destructured parameter", () => {
    test("divides in the default of an object pattern's name", () => {
      expect((({ k = new Box<number> / 2 } = {}) => k)()).toBe(4);
      expect((({ k = (x as Array<number> / 2), l = 1 } = {}) => [k, l])()).toEqual([3, 1]);
    });

    test("divides in the default of an array pattern's name", () => {
      expect((([k = x as Array<number> / 2] = []) => k)()).toBe(3);
      expect((([, [k = `${new Box<number> / 2}`]] = [0, []]) => k)()).toBe("4");
    });

    test("divides in a pattern's computed key", () => {
      expect((({ [new Box<number> / 2]: k }) => k)({ 4: "four" })).toBe("four");
      expect((({ [`${x as Array<number> / 2}`]: k }) => k)({ 3: "three" })).toBe("three");
    });

    test("reads keywords as property names", () => {
      const keyed = ({ class: c, function: f, new: n, as: a = new Box<number> / 2 }) => [c, f, n, a];

      expect(keyed({ class: 1, function: 2, new: 3 })).toEqual([1, 2, 3, 4]);
    });
  });

  describe("in a computed key in a type", () => {
    test("divides in an annotation", () => {
      expect(((p: { [(new Box<number> / 2)]: string }) => p)(6)).toBe(6);
      expect(((p: { [`${x as Array<number> / 2}`]: string }) => p)(6)).toBe(6);
      const value: { [(x as Array<number> / 2)]: string } = { 3: "three" };

      expect(value[3]).toBe("three");
    });

    test("divides in an asserted type", () => {
      expect(0 as { [`${new Box<number> / 2}`]: string }).toBe(0);
      expect(((p = x as { [(new Box<number> / 2)]: string }) => p)()).toBe(6);
    });

    test("divides in the key of a destructured parameter in a type argument list", () => {
      expect(id<({ [(new Box<number> / 2)]: k }: unknown) => void>(6)).toBe(6);
      expect(id<({ [`${x as Array<number> / 2}`]: k }: unknown) => void>(6)).toBe(6);
    });

    test("divides in an ambient class's superclass", () => {
      declare class Erased extends id((new Box<number> / 2), `${x as Array<number> / 2}`) {}

      expect(typeof id).toBe("function");
    });
  });
});
