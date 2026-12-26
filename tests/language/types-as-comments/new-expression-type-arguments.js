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
});

describe("a '<' after new that stays relational", () => {
  class Comparable {
    valueOf() {
      return 1;
    }
  }
  const b = 2;
  const v = 0;
  const low = -1;

  test("with an arithmetic operator after it", () => {
    expect(new Comparable < b + 1 > (v)).toBe(true);
  });

  test("with a logical operator after it", () => {
    expect(new Comparable < b && b > (v)).toBe(true);
  });

  test("with a parenthesis that closes before the '>'", () => {
    expect((new Comparable < b) > (v)).toBe(true);
  });

  test("with a subtraction after a name", () => {
    expect(new Comparable < b - 1 > (v)).toBe(false);
  });

  test("with a subtraction after a variable named out", () => {
    const out = 5;

    expect(new Comparable < out - 1 > (v)).toBe(true);
  });

  test("with a subtraction after a variable named is", () => {
    const is = 5;

    expect(new Comparable < is - 1 > (v)).toBe(true);
  });

  test("with typeof before a negative number", () => {
    expect(new Comparable < typeof - 1 > (v)).toBe(false);
  });

  test("with a conditional expression after it", () => {
    expect(new Comparable < b ? 7 : 2 > (v)).toBe(7);
  });

  test("with an as assertion after it", () => {
    expect(new Comparable < b as number > (v)).toBe(true);
  });

  test("with a satisfies assertion in parentheses after it", () => {
    expect(new Comparable < (b satisfies number) > (v)).toBe(true);
  });

  test("with void and a number after it", () => {
    expect(new Comparable < void 0 > (low)).toBe(true);
  });

  test("with void and a name after it", () => {
    expect(new Comparable < void low > (low)).toBe(true);
  });

  test("with void and an object literal after it", () => {
    expect(new Comparable < void { low } > (low)).toBe(true);
  });
});

describe("type arguments after new", () => {
  class Box<T> {
    value = 42;
  }

  test("a negative number", () => {
    expect(new Box<-1>().value).toBe(42);
  });

  test("a function type whose parameter is destructured by a computed key", () => {
    expect(new Box<({ [a + b]: [c] }: T) => void>().value).toBe(42);
    expect(new Box<new ({ [`k-${a}`]: c }: T) => void>(1).value).toBe(42);
  });

  test("a list in a computed key of an annotation whose last '>' stands before the '='", () => {
    // prettier-ignore
    const boxes: Map<{ [new Box<(A)[]>()]: number }, string>=new Map();

    expect(boxes.size).toBe(0);
  });

  test("after a member of what a template's tag returns", () => {
    const tag = () => ({ Box });

    expect(new tag`t`.Box<number>("a").value).toBe(42);
    expect(new tag`t`.Box < number > ("a")).toBeInstanceOf(Box);
  });

  test("right after a template", () => {
    const tag = () => Box;

    expect(new tag`t`<number>("a").value).toBe(42);
    expect(new tag`t` < number > ("a")).toBeInstanceOf(Box);
  });

  test("a negative bigint after ','", () => {
    expect(new Box<string, -1n>().value).toBe(42);
  });

  test("a negative number after '|'", () => {
    expect(new Box<1 | -1>().value).toBe(42);
  });

  test("a negative number after '&'", () => {
    expect(new Box<string & -1>().value).toBe(42);
  });

  test("a negative number after extends", () => {
    expect(new Box<string extends -1 ? 1 : 2>().value).toBe(42);
  });

  test("a negative number after '?'", () => {
    expect(new Box<string extends number ? -1 : 2>().value).toBe(42);
  });

  test("a negative number after ':'", () => {
    expect(new Box<string extends number ? 1 : -1>().value).toBe(42);
  });

  test("a negative number after '=>'", () => {
    expect(new Box<() => -1>().value).toBe(42);
  });

  test("a negative number after the is of a type predicate", () => {
    expect(new Box<(x: unknown) => x is -1>().value).toBe(42);
  });

  test("a negative number after keyof", () => {
    expect(new Box<keyof -1>().value).toBe(42);
  });

  test("a negative number after readonly", () => {
    expect(new Box<readonly -1[]>().value).toBe(42);
  });

  test("a conditional type", () => {
    expect(new Box<string extends number ? 1 : 2>().value).toBe(42);
  });

  test("a conditional type in a later type argument", () => {
    expect(new Box<string, string extends number ? 1 : 2>().value).toBe(42);
  });

  test("a member named as in an object type", () => {
    expect(new Box<{ as: string }>().value).toBe(42);
  });

  test("a member on the line after a void return type in an object type", () => {
    expect(new Box<{
      f(): void
      g: number
    }>().value).toBe(42);
  });

  test("lists of types in brackets", () => {
    const v = 3;

    expect(new Box<(typeof v)[]>().value).toBe(42);
    expect(new Box<new () => Box>().value).toBe(42);
    expect(new Box<[first: string, second?: number]>().value).toBe(42);
  });

  test("an object type with methods, accessors and signatures", () => {
    expect(new Box<{ read(key: string): number; get size(): number; (x: number): string; [key: string]: unknown }>().value).toBe(42);
  });

  test("a function type with a destructured parameter", () => {
    expect(new Box<({ a, b: [c] }: Pair, ...rest: string[]) => void>().value).toBe(42);
  });

  test("a predicate on a parameter named asserts", () => {
    expect(new Box<{ check(asserts: unknown): asserts is string }>().value).toBe(42);
  });

  test("a constrained infer", () => {
    expect(new Box<string[] extends (infer U extends string)[] ? U : never>().value).toBe(42);
  });

  test("the void type", () => {
    expect(new Box<void>().value).toBe(42);
  });

  test("void before ','", () => {
    expect(new Box<void, string>().value).toBe(42);
  });

  test("void before the '[' of an array type", () => {
    expect(new Box<void[]>().value).toBe(42);
  });

  test("void before '|'", () => {
    expect(new Box<void | number>().value).toBe(42);
  });

  test("void before '&'", () => {
    expect(new Box<void & object>().value).toBe(42);
  });

  test("void before the ']' of a tuple", () => {
    expect(new Box<[void]>().value).toBe(42);
  });

  test("void before the ')' of a parameter list", () => {
    expect(new Box<(x: void) => number>().value).toBe(42);
  });

  test("void before extends", () => {
    expect(new Box<void extends undefined ? 1 : 2>().value).toBe(42);
  });

  test("void before the '?' of a conditional type", () => {
    expect(new Box<string extends void ? 1 : 2>().value).toBe(42);
  });

  test("void before the ':' of a conditional type", () => {
    expect(new Box<string extends number ? void : 1>().value).toBe(42);
  });

  test("void before '>>'", () => {
    expect(new Box<Array<void>>().value).toBe(42);
  });

  test("void before '>>>'", () => {
    expect(new Box<Array<Array<void>>>().value).toBe(42);
  });

  test("void before the default of a type parameter", () => {
    expect(new Box<string, <T extends void = never>() => T>().value).toBe(42);
  });

  test("void before a mapped type's as clause", () => {
    expect(new Box<{ [K in void as string]: K }>().value).toBe(42);
  });

  test("a type predicate whose type is in parentheses", () => {
    expect(new Box<(x: unknown) => x is (string)>().value).toBe(42);
  });

  test("a type predicate on a parameter named from", () => {
    expect(new Box<(from: unknown) => from is (string)>().value).toBe(42);
  });

  test("an assertion predicate whose type is in parentheses", () => {
    expect(new Box<(x: unknown) => asserts x is (string)>().value).toBe(42);
  });

  test("a type predicate of a method signature", () => {
    expect(new Box<{ isReady(x: unknown): x is (string) }>().value).toBe(42);
  });

  test("a typeof query naming a delete property", () => {
    const o = {};
    const box = new Box<typeof o.delete>(1);

    expect(box.value).toBe(42);
  });

  test("a typeof query naming an in property", () => {
    const o = {};
    const box = new Box<typeof o.in>(1);

    expect(box.value).toBe(42);
  });

  test("a typeof query naming an instanceof property", () => {
    const o = {};
    const box = new Box<typeof o.instanceof>(1);

    expect(box.value).toBe(42);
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

test("failed constructor probes preserve a later typeof query naming an in property", () => {
  let constructed = 0;
  class TrackedBox {
    constructor(arg) {
      constructed += arg ?? 0;
    }
    valueOf() {
      return 1;
    }
  }
  const o = {};
  const result =
    new TrackedBox < new TrackedBox < new TrackedBox < new TrackedBox <
    new TrackedBox < new TrackedBox < new TrackedBox < new TrackedBox <
    new TrackedBox < new TrackedBox < new TrackedBox <
    new TrackedBox<typeof o.in>(7);

  expect(result).toBe(false);
  expect(constructed).toBe(7);
});

test("long nested constructor comparisons with trailing conditionals evaluate the comparisons and inner type arguments", () => {
  class A {
    valueOf() {
      return 1;
    }
  }
  class B {
    constructor(value) {
      this.value = value;
    }
    valueOf() {
      return this.value;
    }
  }
  const y = 1;
  const result = [
    new A < new A < new A < new A < new B<1>(7),
    y ? 1 : 2 > (0),
    y ? 1 : 2 > (0),
    y ? 1 : 2 > (0),
    y ? 1 : 2 > (0),
  ];

  expect(result).toEqual([true, 1, 1, 1, 1]);
});

test("long nested constructor comparisons with trailing unary minus evaluate the comparisons and inner type arguments", () => {
  class A {
    valueOf() {
      return 1;
    }
  }
  class B {
    constructor(value) {
      this.value = value;
    }
    valueOf() {
      return this.value;
    }
  }
  const y = 1;
  const result = [
    new A < new A < new A < new A < new B<1>(7),
    - y > (0),
    - y > (0),
    - y > (0),
    - y > (0),
  ];

  expect(result).toEqual([true, false, false, false, false]);
});

test("a call of a function named is in a for-of head after new keeps the comparison reading", () => {
  class One {
    valueOf() {
      return 1;
    }
  }
  const is = (value) => [value];
  const v = 3;

  // prettier-ignore
  expect(new One < (() => { for (const x of is (v)) {} }) > (v)).toBe(false);
});

test("a number on the next line after a new expression's comparisons continues them in JavaScript", () => {
  class One {
    valueOf() {
      return 1;
    }
  }
  const two = 2;
  // prettier-ignore
  const result = new One < two >
    0;

  expect(result).toBe(true);
});

test("a regular expression after a new expression's comparisons is their operand in JavaScript", () => {
  class One {
    valueOf() {
      return 1;
    }
  }
  const two = 2;

  expect(new One < two > /x/.test("x")).toBe(false);
});

test("a division in parentheses after a new expression's < is an operand in JavaScript", () => {
  class One {
    valueOf() {
      return 1;
    }
  }
  const four = 4;

  expect(new One < (four / 2) > (0)).toBe(true);
});

test("type arguments before '(' work while a template after '>' stays a comparison in JavaScript", () => {
  class Box {
    constructor(value) {
      this.value = value;
    }
    valueOf() {
      return 1;
    }
  }
  const b = 2;
  const c = 7;

  expect(new Box < b > (c).value).toBe(7);
  expect(new Box < b > `0`).toBe(true);
});
