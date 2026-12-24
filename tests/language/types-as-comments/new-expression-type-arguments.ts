/*---
description: Type arguments on new expressions in TypeScript files are parsed and ignored at runtime
features: [types-as-comments]
---*/

describe("new expression type arguments in TypeScript", () => {
  test("constructs with an argument list", () => {
    const entries = new Map<string, number>([["answer", 42]]);

    expect(entries.get("answer")).toBe(42);
  });

  test("constructs without an argument list", () => {
    class Box<T> {
      value = 42;
    }

    const box = new Box<number>;

    expect(box.value).toBe(42);
  });

  test("closes nested type arguments with a shift token", () => {
    const nested = new Map<string, Array<number>>();
    const values = new Set<Array<number>>;

    nested.set("values", [1, 2, 3]);
    values.add([4]);

    expect(nested.get("values")[2]).toBe(3);
    expect([...values][0][0]).toBe(4);
  });

  test("failed constructor probes preserve a later successful generic constructor", () => {
    class Comparable {
      valueOf() {
        return 1;
      }
    }

    const result = new Comparable < new Comparable < new Comparable < new Comparable < new Comparable < 2;
    const values = new Set<Array<boolean>>;

    values.add([result]);

    expect(result).toBe(true);
    expect([...values][0][0]).toBe(true);
  });

  test("an operator after '<' keeps a new expression relational", () => {
    class Comparable {
      valueOf() {
        return 1;
      }
    }
    const b = 2;
    const v = 0;

    expect(new Comparable < b + 1 > (v)).toBe(true);
  });

  test("a conditional expression after '<' keeps a new expression relational", () => {
    class Comparable {
      valueOf() {
        return 1;
      }
    }
    const b = 2;
    const v = 0;

    expect(new Comparable < b ? 7 : 2 > (v)).toBe(7);
  });

  test("an assertion after '<' keeps a new expression relational", () => {
    class Comparable {
      valueOf() {
        return 1;
      }
    }
    const b = 2;
    const v = 0;

    expect(new Comparable < b as number > (v)).toBe(true);
  });

  // An index signature keeps a list from being read as type syntax whole, so
  // the token scan decides the next three.
  test("void before the default of a type parameter is a type argument", () => {
    class Box<T, U> {
      value = 42;
    }

    expect(new Box<{ [key: string]: number }, <T extends void = never>() => T>().value).toBe(42);
  });

  test("void before a mapped type's as clause is a type argument", () => {
    class Box<T, U> {
      value = 42;
    }

    expect(new Box<{ [K in void as string]: K }, { [key: string]: number }>().value).toBe(42);
  });

  test("a typeof query naming an in property is a type argument", () => {
    class Box<T, U> {
      value: number;
      constructor(value: number) {
        this.value = value;
      }
    }
    const o = { in: 1 };
    const box = (new Box<{ [key: string]: number }, typeof o.in>(42));

    expect(box.value).toBe(42);
  });
});
