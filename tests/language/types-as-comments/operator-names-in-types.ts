/*---
description: Words spelled like type operators act as names in asserted types, return types, predicates and type parameter lists where TypeScript reads them as names
features: [types-as-comments]
---*/

describe("operator-named words in asserted types", () => {
  test("reads is as the queried binding name in an as typeof assertion", () => {
    const is = 4;
    const value = 5 as typeof is;

    expect(value).toBe(5);
  });

  test("reads satisfies as the queried binding name in an as typeof assertion", () => {
    const satisfies = 4;
    const value = 5 as typeof satisfies;

    expect(value).toBe(5);
  });

  test("reads as as the queried binding name in an as typeof assertion", () => {
    const as = 4;
    const value = 5 as typeof as;

    expect(value).toBe(5);
  });

  test("reads is as the queried binding name in a satisfies typeof assertion", () => {
    const is = 4;
    const value = 5 satisfies typeof is;

    expect(value).toBe(5);
  });

  test("reads satisfies as the queried binding name in a satisfies typeof assertion", () => {
    const satisfies = 4;
    const value = 5 satisfies typeof satisfies;

    expect(value).toBe(5);
  });

  test("reads as as the queried binding name in a satisfies typeof assertion", () => {
    const as = 4;
    const value = 5 satisfies typeof as;

    expect(value).toBe(5);
  });

  test("reads standalone is as a complete type in an as assertion", () => {
    type is = number;
    const value = 5 as is;

    expect(value).toBe(5);
  });

  test("reads a union ending in is as a complete type in an as assertion", () => {
    type is = number;
    const value = 5 as string | is;

    expect(value).toBe(5);
  });

  test("reads a union ending in satisfies as a complete type in an as assertion", () => {
    type satisfies = number;
    const value = 5 as string | satisfies;

    expect(value).toBe(5);
  });

  test("reads keyof applied to a type named is in an as assertion", () => {
    type is = { a: number };
    const value = "a" as keyof is;

    expect(value).toBe("a");
  });

  test("ends an as typeof is assertion before a chained as", () => {
    const is = 4;
    const value = 5 as typeof is as number;

    expect(value).toBe(5);
  });

  test("ends an as typeof is assertion before a chained satisfies", () => {
    const is = 4;
    const value = 5 as typeof is satisfies number;

    expect(value).toBe(5);
  });

  test("ends an as typeof as assertion before a chained as", () => {
    const as = 4;
    const value = 5 as typeof as as number;

    expect(value).toBe(5);
  });

  test("ends a standalone as is assertion before a chained as", () => {
    type is = number;
    const value = 5 as is as number;

    expect(value).toBe(5);
  });

  test("ends an as typeof is assertion before subtraction", () => {
    const is = 4;
    const value = 5 as typeof is - 1;

    expect(value).toBe(4);
  });

  test("ends a standalone as asserts assertion before subtraction", () => {
    type asserts = number;
    const value = 5 as asserts - 1;

    expect(value).toBe(4);
  });

  test("ends a standalone as is assertion before subtraction", () => {
    type is = number;
    const value = 5 as is - 1;

    expect(value).toBe(4);
  });

  test("ends a standalone as asserts assertion before a comparison on the next line", () => {
    type asserts = number;
    const result = 5 as asserts
      < 10;

    expect(result).toBe(true);
  });

  test("ends an as typeof is assertion before a left shift", () => {
    const is = 4;
    const value = 5 as typeof is << 2;

    expect(value).toBe(20);
  });

  test("parses type arguments on an as typeof is assertion", () => {
    const is = <T,>(x: T): T => x;
    const same = is as typeof is<number>;

    expect(same(5)).toBe(5);
  });

  test("ends an as typeof is assertion on a for-of target before of", () => {
    const is = 1;
    let item;
    for (item as typeof is of [7]);

    expect(item).toBe(7);
  });

  test("ends a standalone as is assertion on a for-of target before of", () => {
    type is = number;
    let item;
    for (item as is of [8]);

    expect(item).toBe(8);
  });

  test("ends a standalone as out assertion on a for-of target before of", () => {
    type out = number;
    let item;
    for (item as out of [9]);

    expect(item).toBe(9);
  });

  test("ends a standalone as declare assertion on a for-of target before of", () => {
    type declare = number;
    let item;
    for (item as declare of [10]);

    expect(item).toBe(10);
  });

  test("ends a standalone as out assertion before a chained as", () => {
    type out = number;
    const value = 5 as out as number;

    expect(value).toBe(5);
  });

  test("ends a standalone as out assertion before a chained satisfies", () => {
    type out = number;
    const value = 5 as out satisfies number;

    expect(value).toBe(5);
  });

  test("ends a standalone satisfies out assertion before a chained as", () => {
    type out = number;
    const value = 5 satisfies out as number;

    expect(value).toBe(5);
  });

  test("ends a standalone as declare assertion before a chained as", () => {
    type declare = number;
    const value = 5 as declare as number;

    expect(value).toBe(5);
  });

  test("ends a standalone as declare assertion before a chained satisfies", () => {
    type declare = number;
    const value = 5 as declare satisfies number;

    expect(value).toBe(5);
  });

  test("ends a standalone satisfies declare assertion before a chained as", () => {
    type declare = number;
    const value = 5 satisfies declare as number;

    expect(value).toBe(5);
  });

  test("ends a union ending in out before a chained as", () => {
    type out = number;
    const value = 5 as string | out as number;

    expect(value).toBe(5);
  });

  test("ends a union ending in declare before a chained as", () => {
    type declare = number;
    const value = 5 as string | declare as number;

    expect(value).toBe(5);
  });
});

describe("operator-named words in mapped types, type predicates and type parameters", () => {
  test("remaps a mapped type key after a type named out", () => {
    type out = "a";
    let mapped: { [K in out as string]: number } = { a: 1 };

    expect(mapped.a).toBe(1);
  });

  test("remaps a mapped type key after a type named declare", () => {
    type declare = "a";
    let mapped: { [K in declare as string]: number } = { a: 2 };

    expect(mapped.a).toBe(2);
  });

  test("remaps a mapped type key after a type named abstract", () => {
    type abstract = "a";
    let mapped: { [K in abstract as string]: number } = { a: 3 };

    expect(mapped.a).toBe(3);
  });

  test("remaps a mapped type key after a type named is", () => {
    type is = "a";
    let mapped: { [K in is as string]: number } = { a: 4 };

    expect(mapped.a).toBe(4);
  });

  test("remaps a mapped type key after a type named satisfies", () => {
    type satisfies = "a";
    let mapped: { [K in satisfies as string]: number } = { a: 5 };

    expect(mapped.a).toBe(5);
  });

  test("remaps a mapped type key on the line after a type named asserts", () => {
    type asserts = "a";
    let mapped: {
      [K in asserts
        as string]: number
    } = { a: 6 };

    expect(mapped.a).toBe(6);
  });

  test("reads a type predicate targeting out before an object type and method body", () => {
    class Checker {
      check(out: unknown): out is { a: number } {
        return out !== null;
      }
    }

    expect(new Checker().check({})).toBe(true);
  });

  test("reads a type predicate targeting declare before an object type and method body", () => {
    class Checker {
      check(declare: unknown): declare is { a: number } {
        return declare !== null;
      }
    }

    expect(new Checker().check({})).toBe(true);
  });

  test("reads a type predicate targeting abstract before an object type and method body", () => {
    class Checker {
      check(abstract: unknown): abstract is { a: number } {
        return abstract !== null;
      }
    }

    expect(new Checker().check({})).toBe(true);
  });

  test("reads a type predicate targeting is before an object type and method body", () => {
    class Checker {
      check(is: unknown): is is { a: number } {
        return is !== null;
      }
    }

    expect(new Checker().check({})).toBe(true);
  });

  test("reads a type predicate targeting satisfies before an object type and method body", () => {
    class Checker {
      check(satisfies: unknown): satisfies is { a: number } {
        return satisfies !== null;
      }
    }

    expect(new Checker().check({})).toBe(true);
  });

  test("reads a type predicate targeting keyof before an object type and method body", () => {
    class Checker {
      check(keyof: unknown): keyof is { a: number } {
        return keyof !== null;
      }
    }

    expect(new Checker().check({})).toBe(true);
  });

  test("reads a type predicate targeting asserts before an object type and method body", () => {
    class Checker {
      check(asserts: unknown): asserts is { a: number } {
        return asserts !== null;
      }
    }

    expect(new Checker().check({})).toBe(true);
  });

  test("reads an asserts predicate targeting keyof with is on an arrow return type", () => {
    const check = (keyof: any): asserts keyof is string => {};

    expect(typeof check).toBe("function");
  });

  test("reads an asserts predicate targeting readonly with is on a method return type", () => {
    class Checker {
      check(readonly: unknown): asserts readonly is string {}
      value() {
        return 5;
      }
    }

    expect(new Checker().value()).toBe(5);
  });

  test("reads a type predicate targeting keyof at the start of a function type return", () => {
    let guard: (keyof: unknown) => keyof is string = () => true;

    expect(guard("ok")).toBe(true);
  });

  test("reads a type predicate targeting readonly in a constructor type return", () => {
    class Box {}
    let ctor: new (readonly: unknown) => readonly is string = Box;

    expect(ctor).toBe(Box);
  });

  test("reads a type predicate targeting readonly in an object type method signature", () => {
    let checker: { check(readonly: unknown): readonly is string } = null;

    expect(checker).toBe(null);
  });

  test("reads a type predicate targeting infer in an object type call signature", () => {
    let checker: { (infer: unknown): infer is string } = null;

    expect(checker).toBe(null);
  });

  test("reads a type predicate targeting unique in an object type construct signature", () => {
    let checker: { new (unique: unknown): unique is string } = null;

    expect(checker).toBe(null);
  });

  test("reads a type predicate targeting let in a function type return", () => {
    let guard: (x: unknown) => let is string = () => true;

    expect(guard("ok")).toBe(true);
  });

  test("reads an asserts predicate targeting let in a function type return", () => {
    let check: (x: unknown) => asserts let is string = () => {};

    expect(typeof check).toBe("function");
  });

  test("ends a method return type at asserts unique before the method body", () => {
    class Checker {
      check(unique: unknown): asserts unique {}
      value() {
        return 5;
      }
    }

    expect(new Checker().value()).toBe(5);
  });

  test("ends a method return type at asserts keyof before the method body", () => {
    class Checker {
      check(keyof: unknown): asserts keyof {}
      value() {
        return 6;
      }
    }

    expect(new Checker().value()).toBe(6);
  });

  test("ends a method return type at asserts asserts before the method body", () => {
    class Checker {
      check(asserts: unknown): asserts asserts {}
      value() {
        return 7;
      }
    }

    expect(new Checker().value()).toBe(7);
  });

  test("ends a union return type at keyof is before a method body", () => {
    type is = { a: number };
    class Reader {
      read(): string | keyof is {
        return "a";
      }
    }

    expect(new Reader().read()).toBe("a");
  });

  test("ends a conditional return type at keyof is after a parenthesized true branch", () => {
    type is = { a: number };
    class Reader {
      read<T, U, A>(): T extends U ? (A) : keyof is {
        return "a";
      }
    }

    expect(new Reader().read()).toBe("a");
  });

  test("accepts the out variance modifier in a function type parameter list", () => {
    const id: <out T>(value: T) => T = (value) => value;

    expect(id(7)).toBe(7);
  });

  test("accepts the combined in out variance modifier in a function type parameter list", () => {
    const id: <in out T>(value: T) => T = (value) => value;

    expect(id(8)).toBe(8);
  });

  test("accepts the combined const out modifier in a function type parameter list", () => {
    const id: <const out T>(value: T) => T = (value) => value;

    expect(id(9)).toBe(9);
  });

  test("accepts the out variance modifier in an object type method signature", () => {
    let holder: { read<out T>(): T } = null;

    expect(holder).toBe(null);
  });

  test("accepts the in and const modifiers in an object type method signature", () => {
    let holder: { read<const in out T>(): T } = null;

    expect(holder).toBe(null);
  });

  test("accepts the out variance modifier on a generic arrow function", () => {
    const id = <out T>(value: T): T => value;

    expect(id(10)).toBe(10);
  });

  test("accepts a computed property key using satisfies inside an object type", () => {
    const key = "value";
    let boxed: { [key satisfies string]: number } = { value: 11 };

    expect(boxed.value).toBe(11);
  });
});

describe("operator-named words in method return types before a body", () => {
  test("ends a method return type at typeof is before the method body", () => {
    const is = 1;
    class Reader {
      read(): typeof is {
        return 1;
      }
    }

    expect(new Reader().read()).toBe(1);
  });

  test("ends a method return type at typeof ns.keyof before the method body", () => {
    const ns = { keyof: 1 };
    class Reader {
      read(): typeof ns.keyof {
        return 2;
      }
    }

    expect(new Reader().read()).toBe(2);
  });

  test("ends a method return type at standalone asserts before the method body", () => {
    type asserts = number;
    class Reader {
      read(): asserts {
        return 3;
      }
    }

    expect(new Reader().read()).toBe(3);
  });

  test("ends a method return type at standalone is before the method body", () => {
    type is = number;
    class Reader {
      read(): is {
        return 4;
      }
    }

    expect(new Reader().read()).toBe(4);
  });

  test("ends a method return type at standalone in before the method body", () => {
    class Reader {
      read(): in {
        return 5;
      }
    }

    expect(new Reader().read()).toBe(5);
  });

  test("ends a method return type at standalone const before the method body", () => {
    class Reader {
      read(): const {
        return 6;
      }
    }

    expect(new Reader().read()).toBe(6);
  });

  test("keeps keyof attached to an object type before a method body", () => {
    class Reader {
      read(): keyof { a: number } {
        return "a";
      }
    }

    expect(new Reader().read()).toBe("a");
  });

  test("keeps a type predicate attached to an object type before a method body", () => {
    class Reader {
      check(value: unknown): value is { a: number } {
        return value !== null;
      }
    }

    expect(new Reader().check({})).toBe(true);
  });

  test("keeps an asserts type predicate attached to an object type before a method body", () => {
    let called = false;
    class Reader {
      check(value: unknown): asserts value is { a: number } {
        called = value !== null;
      }
    }

    new Reader().check({});

    expect(called).toBe(true);
  });

  test("ends an asserts parameter predicate before the method body", () => {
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
