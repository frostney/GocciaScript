/*---
description: Type arguments on new expressions are parsed and ignored at runtime
features: [types-as-comments]
---*/

describe("new expression type arguments", () => {
  test("constructs built-ins with erased type arguments", () => {
    const entries = new Map<string, string>([["name", "Goccia"]]);
    const values = new Set<number>([1, 2, 2]);

    expect(entries.get("name")).toBe("Goccia");
    expect(values.size).toBe(2);
  });

  test("supports nested and object type arguments", () => {
    const nested = new Map<string, Array<number>>();
    const records = new Set<{ value: number }>();

    nested.set("values", [1, 2, 3]);
    records.add({ value: 42 });

    expect(nested.get("values")[2]).toBe(3);
    expect([...records][0].value).toBe(42);
  });

  test("supports type arguments on member-expression constructors", () => {
    const entries = new globalThis.Map<string, number>([["answer", 42]]);

    expect(entries.get("answer")).toBe(42);
  });

  test("constructs without an explicit argument list", () => {
    class Box<T> {
      value = 42;
    }

    const box = new Box<number>;

    expect(box.value).toBe(42);
  });

  test("preserves relational expressions following new expressions", () => {
    class Comparable {
      valueOf() {
        return 1;
      }
    }

    expect(new Comparable < 2).toBe(true);
    expect(new Comparable < 2 > 0).toBe(true);
    expect(new Comparable() < 2).toBe(true);
    expect(new Comparable < /x/.test("x")).toBe(false);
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
    expect(new Comparable < b && b > (v)).toBe(true);
  });

  test("a parenthesis that closes before '>' keeps a new expression relational", () => {
    class Comparable {
      valueOf() {
        return 1;
      }
    }
    const b = 2;
    const v = 0;

    expect((new Comparable < b) > (v)).toBe(true);
  });

  test("a subtraction after '<' keeps a new expression relational", () => {
    class Comparable {
      valueOf() {
        return 1;
      }
    }
    const b = 2;
    const out = 5;
    const is = 5;
    const v = 0;

    expect(new Comparable < b - 1 > (v)).toBe(false);
    expect(new Comparable < out - 1 > (v)).toBe(true);
    expect(new Comparable < is - 1 > (v)).toBe(true);
    expect(new Comparable < typeof - 1 > (v)).toBe(false);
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
    expect(new Comparable < (b satisfies number) > (v)).toBe(true);
  });

  test("void with an operand after '<' keeps a new expression relational", () => {
    class Comparable {
      valueOf() {
        return 1;
      }
    }
    const low = -1;

    expect(new Comparable < void 0 > (low)).toBe(true);
    expect(new Comparable < void -1 > (low)).toBe(true);
    expect(new Comparable < void { low } > (low)).toBe(true);
  });

  test("a negative number is a type argument", () => {
    class Box<T> {
      value = 42;
    }

    expect(new Box<-1>().value).toBe(42);
    expect(new Box<string, -1n>().value).toBe(42);
  });

  test("a negative number where a type may start is a type argument", () => {
    class Box<T> {
      value = 42;
    }

    expect(new Box<1 | -1>().value).toBe(42);
    expect(new Box<string & -1>().value).toBe(42);
    expect(new Box<string extends -1 ? -2 : -3>().value).toBe(42);
    expect(new Box<() => -1>().value).toBe(42);
    expect(new Box<(x: unknown) => x is -1>().value).toBe(42);
    expect(new Box<keyof -1, readonly -1[]>().value).toBe(42);
  });

  test("a member on the line after a void return type in an object type is a type argument", () => {
    class Box<T> {
      value = 42;
    }

    expect(new Box<{
      f(): void
      g: number
    }>().value).toBe(42);
  });

  test("a conditional type and the void type are type arguments", () => {
    class Box<T> {
      value = 42;
    }

    expect(new Box<string extends number ? 1 : 2>().value).toBe(42);
    expect(new Box<void>().value).toBe(42);
    expect(new Box<void | -1, void[]>().value).toBe(42);
  });
});

test("failed constructor probes preserve a later successful generic constructor", () => {
  class Comparable {
    valueOf() {
      return 1;
    }
  }
  const result = new Comparable < new Comparable < new Comparable < new Comparable < new Comparable < new Comparable < new Comparable < new Comparable < new Comparable < new Comparable < new Comparable < 2;
  const values = new Set<Array<number>>;
  values.add([result]);
  expect([...values][0][0]).toBe(true);
});
