/*---
description: Words spelled like type operators act as names in asserted types and method return types where TypeScript reads them as names
features: [types-as-comments]
---*/

describe("operator-named words in asserted types", () => {
  test("as typeof is", () => {
    const is = 4;
    const value = 5 as typeof is;

    expect(value).toBe(5);
  });

  test("as typeof satisfies", () => {
    const satisfies = 4;
    const value = 5 as typeof satisfies;

    expect(value).toBe(5);
  });

  test("as typeof as", () => {
    const as = 4;
    const value = 5 as typeof as;

    expect(value).toBe(5);
  });

  test("satisfies typeof is", () => {
    const is = 4;
    const value = 5 satisfies typeof is;

    expect(value).toBe(5);
  });

  test("satisfies typeof satisfies", () => {
    const satisfies = 4;
    const value = 5 satisfies typeof satisfies;

    expect(value).toBe(5);
  });

  test("satisfies typeof as", () => {
    const as = 4;
    const value = 5 satisfies typeof as;

    expect(value).toBe(5);
  });

  test("as standalone type named is", () => {
    type is = number;
    const value = 5 as is;

    expect(value).toBe(5);
  });

  test("as union ending in type named is", () => {
    type is = number;
    const value = 5 as string | is;

    expect(value).toBe(5);
  });

  test("as union ending in type named satisfies", () => {
    type satisfies = number;
    const value = 5 as string | satisfies;

    expect(value).toBe(5);
  });

  test("as keyof of a type named is", () => {
    type is = { a: number };
    const value = "a" as keyof is;

    expect(value).toBe("a");
  });

  test("chained as after typeof is", () => {
    const is = 4;
    const value = 5 as typeof is as number;

    expect(value).toBe(5);
  });

  test("chained satisfies after typeof is", () => {
    const is = 4;
    const value = 5 as typeof is satisfies number;

    expect(value).toBe(5);
  });

  test("chained as after typeof as", () => {
    const as = 4;
    const value = 5 as typeof as as number;

    expect(value).toBe(5);
  });

  test("chained as after standalone type named is", () => {
    type is = number;
    const value = 5 as is as number;

    expect(value).toBe(5);
  });

  test("subtraction after typeof is", () => {
    const is = 4;
    const value = 5 as typeof is - 1;

    expect(value).toBe(4);
  });

  test("subtraction after standalone type named asserts", () => {
    type asserts = number;
    const value = 5 as asserts - 1;

    expect(value).toBe(4);
  });

  test("subtraction after standalone type named is", () => {
    type is = number;
    const value = 5 as is - 1;

    expect(value).toBe(4);
  });

  test("comparison on the line after standalone type named asserts", () => {
    type asserts = number;
    const result = 5 as asserts
      < 10;

    expect(result).toBe(true);
  });

  test("shift after typeof is", () => {
    const is = 4;
    const value = 5 as typeof is << 2;

    expect(value).toBe(20);
  });

  test("type arguments on typeof is", () => {
    const is = <T,>(x: T): T => x;
    const same = is as typeof is<number>;

    expect(same(5)).toBe(5);
  });

  test("for-of target asserted as typeof is", () => {
    const is = 1;
    let item;
    for (item as typeof is of [7]);

    expect(item).toBe(7);
  });

  test("for-of target asserted as standalone type named is", () => {
    type is = number;
    let item;
    for (item as is of [8]);

    expect(item).toBe(8);
  });

  test("for-of target asserted as standalone type named out", () => {
    type out = number;
    let item;
    for (item as out of [9]);

    expect(item).toBe(9);
  });

  test("for-of target asserted as standalone type named declare", () => {
    type declare = number;
    let item;
    for (item as declare of [10]);

    expect(item).toBe(10);
  });

  test("chained as after standalone type named out", () => {
    type out = number;
    const value = 5 as out as number;

    expect(value).toBe(5);
  });

  test("chained satisfies after standalone type named out", () => {
    type out = number;
    const value = 5 as out satisfies number;

    expect(value).toBe(5);
  });

  test("satisfies standalone type named out followed by as", () => {
    type out = number;
    const value = 5 satisfies out as number;

    expect(value).toBe(5);
  });

  test("chained as after standalone type named declare", () => {
    type declare = number;
    const value = 5 as declare as number;

    expect(value).toBe(5);
  });

  test("chained satisfies after standalone type named declare", () => {
    type declare = number;
    const value = 5 as declare satisfies number;

    expect(value).toBe(5);
  });

  test("satisfies standalone type named declare followed by as", () => {
    type declare = number;
    const value = 5 satisfies declare as number;

    expect(value).toBe(5);
  });

  test("chained as after union ending in out", () => {
    type out = number;
    const value = 5 as string | out as number;

    expect(value).toBe(5);
  });

  test("chained as after union ending in declare", () => {
    type declare = number;
    const value = 5 as string | declare as number;

    expect(value).toBe(5);
  });
});

describe("operator-named words in mapped types, type predicates and type parameters", () => {
  test("mapped type key remapping after type named out", () => {
    type out = "a";
    let mapped: { [K in out as string]: number } = { a: 1 };

    expect(mapped.a).toBe(1);
  });

  test("mapped type key remapping after type named declare", () => {
    type declare = "a";
    let mapped: { [K in declare as string]: number } = { a: 2 };

    expect(mapped.a).toBe(2);
  });

  test("mapped type key remapping after type named abstract", () => {
    type abstract = "a";
    let mapped: { [K in abstract as string]: number } = { a: 3 };

    expect(mapped.a).toBe(3);
  });

  test("mapped type key remapping after type named is", () => {
    type is = "a";
    let mapped: { [K in is as string]: number } = { a: 4 };

    expect(mapped.a).toBe(4);
  });

  test("mapped type key remapping after type named satisfies", () => {
    type satisfies = "a";
    let mapped: { [K in satisfies as string]: number } = { a: 5 };

    expect(mapped.a).toBe(5);
  });

  test("mapped type key remapping on the line after type named asserts", () => {
    type asserts = "a";
    let mapped: {
      [K in asserts
        as string]: number
    } = { a: 6 };

    expect(mapped.a).toBe(6);
  });

  test("type predicate with parameter named out before an object type and method body", () => {
    class Checker {
      check(out: unknown): out is { a: number } {
        return out !== null;
      }
    }

    expect(new Checker().check({})).toBe(true);
  });

  test("type predicate with parameter named declare before an object type and method body", () => {
    class Checker {
      check(declare: unknown): declare is { a: number } {
        return declare !== null;
      }
    }

    expect(new Checker().check({})).toBe(true);
  });

  test("type predicate with parameter named abstract before an object type and method body", () => {
    class Checker {
      check(abstract: unknown): abstract is { a: number } {
        return abstract !== null;
      }
    }

    expect(new Checker().check({})).toBe(true);
  });

  test("type predicate with parameter named is before an object type and method body", () => {
    class Checker {
      check(is: unknown): is is { a: number } {
        return is !== null;
      }
    }

    expect(new Checker().check({})).toBe(true);
  });

  test("type predicate with parameter named satisfies before an object type and method body", () => {
    class Checker {
      check(satisfies: unknown): satisfies is { a: number } {
        return satisfies !== null;
      }
    }

    expect(new Checker().check({})).toBe(true);
  });

  test("type predicate with parameter named keyof before an object type and method body", () => {
    class Checker {
      check(keyof: unknown): keyof is { a: number } {
        return keyof !== null;
      }
    }

    expect(new Checker().check({})).toBe(true);
  });

  test("type predicate with parameter named asserts before an object type and method body", () => {
    class Checker {
      check(asserts: unknown): asserts is { a: number } {
        return asserts !== null;
      }
    }

    expect(new Checker().check({})).toBe(true);
  });

  test("union return type ending in keyof is before a method body", () => {
    type is = { a: number };
    class Reader {
      read(): string | keyof is {
        return "a";
      }
    }

    expect(new Reader().read()).toBe("a");
  });

  test("variance modifier out in a function type parameter list", () => {
    const id: <out T>(value: T) => T = (value) => value;

    expect(id(7)).toBe(7);
  });

  test("combined in out variance modifier in a function type parameter list", () => {
    const id: <in out T>(value: T) => T = (value) => value;

    expect(id(8)).toBe(8);
  });

  test("combined const out modifier in a function type parameter list", () => {
    const id: <const out T>(value: T) => T = (value) => value;

    expect(id(9)).toBe(9);
  });

  test("computed property key using satisfies inside an object type", () => {
    const key = "value";
    let boxed: { [key satisfies string]: number } = { value: 11 };

    expect(boxed.value).toBe(11);
  });
});

describe("operator-named words in method return types before a body", () => {
  test("typeof is before a method body", () => {
    const is = 1;
    class Reader {
      read(): typeof is {
        return 1;
      }
    }

    expect(new Reader().read()).toBe(1);
  });

  test("typeof ns.keyof before a method body", () => {
    const ns = { keyof: 1 };
    class Reader {
      read(): typeof ns.keyof {
        return 2;
      }
    }

    expect(new Reader().read()).toBe(2);
  });

  test("standalone asserts before a method body", () => {
    type asserts = number;
    class Reader {
      read(): asserts {
        return 3;
      }
    }

    expect(new Reader().read()).toBe(3);
  });

  test("standalone is before a method body", () => {
    type is = number;
    class Reader {
      read(): is {
        return 4;
      }
    }

    expect(new Reader().read()).toBe(4);
  });

  test("keyof before an object type and method body", () => {
    class Reader {
      read(): keyof { a: number } {
        return "a";
      }
    }

    expect(new Reader().read()).toBe("a");
  });

  test("type predicate before an object type and method body", () => {
    class Reader {
      check(value: unknown): value is { a: number } {
        return value !== null;
      }
    }

    expect(new Reader().check({})).toBe(true);
  });

  test("asserts type predicate before an object type and method body", () => {
    let called = false;
    class Reader {
      check(value: unknown): asserts value is { a: number } {
        called = value !== null;
      }
    }

    new Reader().check({});

    expect(called).toBe(true);
  });

  test("asserts parameter predicate before a method body", () => {
    let called = false;
    class Reader {
      check(value: unknown): asserts value {
        called = Boolean(value);
      }
    }

    new Reader().check(true);

    expect(called).toBe(true);
  });
});
