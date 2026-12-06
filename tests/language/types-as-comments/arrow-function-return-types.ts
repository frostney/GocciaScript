/*---
description: Arrow functions whose return types are function, constructor, generic function, predicate, or conditional types keep the type's own `=>` inside the return type
features: [types-as-comments, arrow-function]
---*/

describe("arrow functions with function and constructor return types", () => {
  test("function return type on a zero-parameter arrow", () => {
    const make = (): (x: number) => number => (x) => x * 2;

    expect(make()(4)).toBe(8);
  });

  test("function return type on a parameterized arrow capturing its argument", () => {
    const make = (k: number): (x: number) => number => (x) => x * k;

    expect(make(3)(4)).toBe(12);
  });

  test("zero-parameter function return type", () => {
    const pick = (): () => void => () => {};

    expect(pick()()).toBeUndefined();
  });

  test("function return type with a block arrow body", () => {
    const make = (): (x: number) => void => {
      return (x) => {};
    };

    expect(typeof make()).toBe("function");
  });

  test("generic function return type", () => {
    const make = (): <T>(x: T) => T => (x) => x;

    expect(make()(4)).toBe(4);
  });

  test("generic function return type closing nested angle brackets with >>", () => {
    const make = (): <T extends Array<number>>(x: T) => T => (x) => x;

    expect(make()([4])[0]).toBe(4);
  });

  test("generic function return type closing triply nested angle brackets with >>>", () => {
    const make = (): <T = Array<Array<number>>>(x: T) => T => (x) => x;

    expect(make()([[7]])[0][0]).toBe(7);
  });

  test("constructor return type", () => {
    const make = (): new () => object => Object;

    expect(make() === Object).toBe(true);
  });

  test("generic constructor return type", () => {
    const make = (): new <T>(x: T) => T => Object;

    expect(make() === Object).toBe(true);
  });

  test("abstract constructor return type", () => {
    const make = (): abstract new () => object => Object;

    expect(make() === Object).toBe(true);
  });

  test("abstract generic constructor return type", () => {
    const make = (): abstract new <T>(x: T) => T => Object;

    expect(make() === Object).toBe(true);
  });

  test("type predicate return type with a function type", () => {
    const isFn = (a: unknown): a is (x: number) => void =>
      typeof a === "function";

    expect(isFn(1)).toBe(false);
    expect(isFn(() => {})).toBe(true);
  });

  test("type predicate return type with a generic function type", () => {
    const isGeneric = (a: unknown): a is <T>(x: T) => T =>
      typeof a === "function";

    expect(isGeneric((x: number) => x)).toBe(true);
  });

  test("type predicate return type with a constructor type", () => {
    const isCtor = (a: unknown): a is new () => object =>
      typeof a === "function";

    expect(isCtor(Object)).toBe(true);
  });

  test("type predicate return type with an abstract constructor type", () => {
    const isAbstractCtor = (a: unknown): a is abstract new () => object =>
      typeof a === "function";

    expect(isAbstractCtor(Object)).toBe(true);
  });

  test("assertion predicate return type with a function type", () => {
    let checked = false;
    const assertFn = (a: unknown): asserts a is (x: number) => void => {
      if (typeof a !== "function") {
        throw new Error("not a function");
      }
      checked = true;
    };

    assertFn(() => {});
    expect(checked).toBe(true);
  });

  test("this type predicate return type with a function type", () => {
    const checkThis = (): this is (x: number) => void =>
      typeof this === "function";

    expect(checkThis()).toBe(false);
  });

  test("asserts this type predicate return type with a function type", () => {
    let called = false;
    const assertThis = (): asserts this is (x: number) => void => {
      called = true;
    };

    assertThis();
    expect(called).toBe(true);
  });

  test("type predicate whose parameter is named abstract", () => {
    const check = (abstract: unknown): abstract is () => void =>
      typeof abstract === "function";

    expect(check(() => {})).toBe(true);
  });

  test("type predicate whose parameter is named asserts", () => {
    const check = (asserts: unknown): asserts is () => void =>
      typeof asserts === "function";

    expect(check(() => {})).toBe(true);
  });

  test("type predicate whose parameter is a contextual keyword", () => {
    const check = (as: unknown): as is () => void =>
      typeof as === "function";

    expect(check(() => {})).toBe(true);
  });

  test("function return type that itself returns a type predicate", () => {
    const makeGuard = (): (a: unknown) => a is (x: number) => void =>
      (a) => typeof a === "function";

    expect(makeGuard()(() => {})).toBe(true);
    expect(makeGuard()(42)).toBe(false);
  });

  test("curried function return type", () => {
    const make = (): (a: number) => (b: number) => number =>
      (a) => (b) => a + b;

    expect(make()(2)(3)).toBe(5);
  });

  test("function return type returning a generic function type", () => {
    const make = (): (a: number) => <T>(b: T) => T =>
      (a) => (b) => b;

    expect(make()(1)(9)).toBe(9);
  });

  test("function return type returning a constructor type", () => {
    const make = (): (a: number) => new () => object =>
      (a) => Object;

    expect(make()(1) === Object).toBe(true);
  });

  test("constructor return type returning a function type", () => {
    const make = (): new () => (a: number) => number => Object;

    expect(make() === Object).toBe(true);
  });

  test("nested arrows whose bodies are return-typed arrows returning functions", () => {
    const make = (): (a: number) => (b: number) => number =>
      (a: number): (b: number) => number =>
      (b: number): number => a + b;

    expect(make()(5)(7)).toBe(12);
  });

  test("conditional return type with a function type in the true branch", () => {
    const make = <T>(): T extends number ? (x: number) => number : string =>
      ((x: number) => x + 1) as any;

    expect((make() as (x: number) => number)(5)).toBe(6);
  });

  test("conditional return type with a function type in the false branch", () => {
    const make = <T>(): T extends number ? string : (x: number) => number =>
      ((x: number) => x + 2) as any;

    expect((make() as (x: number) => number)(5)).toBe(7);
  });

  test("conditional return type with function types in both branches", () => {
    const make = <T>(): T extends number
      ? (x: number) => number
      : (y: string) => string => ((x: number) => x + 3) as any;

    expect((make() as (x: number) => number)(5)).toBe(8);
  });

  test("conditional return type with a function type in its extends clause", () => {
    const make = <T>(): T extends (x: number) => number ? number : string =>
      9 as any;

    expect(make()).toBe(9);
  });

  test("conditional return type with a constrained infer extends function type", () => {
    const make = <T>(): T extends infer R extends (x: number) => number
      ? R
      : never => ((x: number) => x * 2) as any;

    expect((make() as (x: number) => number)(6)).toBe(12);
  });

  test("function return type with optional and rest parameters", () => {
    const make = (): (a: number, b?: string, ...rest: boolean[]) => number =>
      (a) => a + 1;

    expect(make()(4)).toBe(5);
  });

  test("function return type with a trailing comma in its parameter list", () => {
    const make = (): (a: number,) => number => (a) => a + 2;

    expect(make()(4)).toBe(6);
  });

  test("function return type with an array destructuring parameter", () => {
    const sumPair = (): ([a, b]: [number, number]) => number =>
      ([a, b]) => a + b;

    expect(sumPair()([2, 3])).toBe(5);
  });

  test("function return type with an object destructuring parameter", () => {
    const sumObj = (): ({ a, b }: { a: number; b: number }) => number =>
      ({ a, b }) => a + b;

    expect(sumObj()({ a: 4, b: 5 })).toBe(9);
  });

  test("function return type with a computed property destructuring parameter", () => {
    const key = "a";
    const read = (): ({ [key]: value }: { a: number }) => number =>
      ({ [key]: value }) => value * 2;

    expect(read()({ a: 7 })).toBe(14);
  });

  test("function return type with a let-named parameter", () => {
    const make = (): (let: number) => number => (n) => n + 1;

    expect(make()(4)).toBe(5);
  });

  test("function return type with generic and template literal parameter types", () => {
    const make = (): (
      m: Map<string, number>,
      tag: `id-${number}`,
    ) => number => (m) => m.size;

    expect(make()(new Map([["a", 1]]), "id-1")).toBe(1);
  });

  test("function return type with a this parameter", () => {
    const withThis = (): (this: unknown, x: number) => number => (x) => x + 1;

    expect(withThis()(3)).toBe(4);
  });

  test("function return type with a default parameter initializer", () => {
    const withDefault = (): (x = 1) => number => (x) => x + 2;

    expect(withDefault()(3)).toBe(5);
  });

  test("function return type with a readonly parameter modifier", () => {
    const withModifier = (): (readonly [number]) => [number] => ([n]) => [n * 2];

    expect(withModifier()([3])[0]).toBe(6);
  });

  test("async arrow with an unparenthesized function return type", async () => {
    const make = async (): (x: number) => number => (x) => x * 2;
    const fn = await make();

    expect(fn(4)).toBe(8);
  });

  test("async generic arrow with an unparenthesized function return type", async () => {
    const make = async <T>(): (x: T) => T => (x) => x;
    const fn = await make<number>();

    expect(fn(9)).toBe(9);
  });

  test("generic arrow with an unparenthesized function return type", () => {
    const make = <T>(): (x: T) => T => (x) => x;

    expect(make<number>()(7)).toBe(7);
  });

  test("arrow returning a function type passed as a call argument", () => {
    const apply = (fn: () => (x: number) => number): number => fn()(6);

    expect(apply((): (x: number) => number => (x) => x * 2)).toBe(12);
  });

  test("arrow returning a function type as a class field initializer", () => {
    class Factory {
      make = (): (x: number) => number => (x) => x * 3;
    }

    expect(new Factory().make()(4)).toBe(12);
  });

  test("arrow returning a function type inside an object literal", () => {
    const holder = {
      make: (): (x: number) => number => (x) => x + 1,
    };

    expect(holder.make()(5)).toBe(6);
  });

  test("arrow returning a function type inside an array literal", () => {
    const list = [(): (x: number) => number => (x) => x + 2];

    expect(list[0]()(5)).toBe(7);
  });

  test("arrow returning a function type inside a conditional consequent", () => {
    const pick = (flag: boolean) =>
      flag
        ? (x: number): (y: number) => number => (y) => x + y
        : (x: number): (y: number) => number => (y) => x - y;

    expect(pick(true)(10)(3)).toBe(13);
    expect(pick(false)(10)(3)).toBe(7);
  });

  test("function return type ending in a type argument list without space before =>", () => {
    const make = (): (x: number) => Array<number>=> (x) => [x];

    expect(make()(3)[0]).toBe(3);
  });

  test("line break before the function type's own =>", () => {
    const make = (): (x: number)
      => number => (x) => x * 2;

    expect(make()(6)).toBe(12);
  });

  test("arrow returning a function type used as a parameter default value", () => {
    const run = (f = (): (x: number) => number => (x) => x * 2) => f()(3);

    expect(run()).toBe(6);
  });

  test("function return type whose result has an array suffix", () => {
    const make = (): (x: number) => number[] => (x) => [x, x + 1];

    expect(make()(3)).toEqual([3, 4]);
  });

  test("function return type with a template substitution in a later parameter default", () => {
    const make = (): (x: number, y = `a${1}b`) => number => (x) => x * 2;

    expect(make()(4)).toBe(8);
  });

  test("function return type with a template substitution in a single parameter default", () => {
    const b = 2;
    const make = (): (x = `a${b}c`) => number => (x) => Number(x) + 1;

    expect(make()(4)).toBe(5);
  });

  test("function return type with a template substitution in an array destructuring default", () => {
    const b = 3;
    const make = (): ([a = `${b}`]) => number => ([a]) => Number(a) * 2;

    expect(make()([4])).toBe(8);
  });

  test("function return type with a template substitution in a computed property destructuring parameter", () => {
    const b = 1;
    const make = (): ({ [`a${b}`]: v }) => number => ({ a1: v }) => v + 5;

    expect(make()({ a1: 4 })).toBe(9);
  });

  test("function return type with two template substitutions in a parameter default", () => {
    const make = (): (y = `a${1}b${2}c`) => number => (y) => Number(y) + 3;

    expect(make()(4)).toBe(7);
  });

  test("function return type with a nested template literal in a parameter default", () => {
    const make = (): (y = `a${`b${1}c`}d`) => number => (y) => Number(y) + 4;

    expect(make()(4)).toBe(8);
  });

  test("function return type with a template substitution inside a generic parameter type", () => {
    const make = (): (x: Record<`a${string}`, number>) => number =>
      (x) => x.a1 + 1;

    expect(make()({ a1: 6 })).toBe(7);
  });

  test("function return type closing nested angle brackets inside a parameter type with >>", () => {
    const make = (): (x: Array<Array<number>>) => number => (x) => x.length;

    expect(make()([[1]])).toBe(1);
  });

  test("function return type whose own return type is a union", () => {
    const make = (): (x: number) => number | string => (x) => x + 1;

    expect(make()(1)).toBe(2);
  });

  test("type predicate return type with a function type declaring a this parameter", () => {
    const isBound = (
      a: unknown,
    ): a is (this: unknown, x: number) => number => typeof a === "function";

    expect(isBound((x: number) => x)).toBe(true);
    expect(isBound(42)).toBe(false);
  });

  test("zero-parameter arrow returning a function type inside a conditional consequent", () => {
    const pick = (flag: boolean) =>
      flag
        ? (): (x: number) => number => (x) => x + 1
        : (): (x: number) => number => (x) => x - 1;

    expect(pick(true)()(5)).toBe(6);
    expect(pick(false)()(5)).toBe(4);
  });

  test("function return type with an array binding pattern nested 65 levels deep", () => {
    const get = (): ([[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[a]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]) => number => 5;

    expect(get()).toBe(5);
  });

  test("function return type with an array binding pattern nested 200 levels deep", () => {
    const get = (): ([[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[a]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]) => number => 5;

    expect(get()).toBe(5);
  });

  test("function return type with an object binding pattern nested 65 levels deep", () => {
    const get = (): ({a:{a:{a:{a:{a:{a:{a:{a:{a:{a:{a:{a:{a:{a:{a:{a:{a:{a:{a:{a:{a:{a:{a:{a:{a:{a:{a:{a:{a:{a:{a:{a:{a:{a:{a:{a:{a:{a:{a:{a:{a:{a:{a:{a:{a:{a:{a:{a:{a:{a:{a:{a:{a:{a:{a:{a:{a:{a:{a:{a:{a:{a:{a:{a:{a:b}}}}}}}}}}}}}}}}}}}}}}}}}}}}}}}}}}}}}}}}}}}}}}}}}}}}}}}}}}}}}}}}}) => number => 5;

    expect(get()).toBe(5);
  });

  test("function return type with a satisfies expression in a computed property parameter", () => {
    const a = 1;
    const get = (): ({ [a satisfies number]: x }) => number => 5;

    expect(get()).toBe(5);
  });

  test("function return type with a satisfies object type in a computed property parameter", () => {
    const a = { k: 1 };
    const get = (): ({ [a satisfies { k: number }]: x }) => number => 5;

    expect(get()).toBe(5);
  });

  test("function return type with an as expression in a computed property parameter", () => {
    const a = 1;
    const get = (): ({ [a as number]: x }) => number => 5;

    expect(get()).toBe(5);
  });

  test("function return type with an as keyof expression in a computed property parameter", () => {
    type Keys = { a: number };
    const a = "a";
    const get = (): ({ [a as keyof Keys]: x }) => number => 5;

    expect(get()).toBe(5);
  });

  test("function return type with an async arrow in a computed property parameter", () => {
    const get = (): ({ [async x => 1]: y }) => number => 5;

    expect(get()).toBe(5);
  });

  test("function return type with an await expression in a computed property parameter", async () => {
    const run = async (x: unknown) => {
      const get = (): ({ [await x]: y }) => number => 5;

      return get();
    };

    expect(await run(1)).toBe(5);
  });

  test("function return type with a yield expression in a computed property parameter", () => {
    class Holder {
      *run(x: unknown) {
        const get = (): ({ [yield x]: y }) => number => 5;

        return get();
      }
    }

    const it = new Holder().run(1);

    expect(it.next().value).toBe(5);
  });

  test("function return type with a typeof expression in a computed property parameter", () => {
    const x = 1;
    const get = (): ({ [typeof x]: y }) => number => 5;

    expect(get()).toBe(5);
  });

  test("function return type with a void expression in a computed property parameter", () => {
    const x = 1;
    const get = (): ({ [void x]: y }) => number => 5;

    expect(get()).toBe(5);
  });

  test("function return type with a new expression in a computed property parameter", () => {
    class Key {}
    const get = (): ({ [new Key]: y }) => number => 5;

    expect(get()).toBe(5);
  });

  test("function return type with a delete expression in a computed property parameter", () => {
    const box = { y: 1 };
    const get = (): ({ [delete box.y]: z }) => number => 5;

    expect(get()).toBe(5);
  });

  test("function return type with an in expression in a computed property parameter", () => {
    const k = "a";
    const obj = { a: 1 };
    const get = (): ({ [k in obj]: z }) => number => 5;

    expect(get()).toBe(5);
  });

  test("function return type with an instanceof expression in a computed property parameter", () => {
    const obj = {};
    const get = (): ({ [obj instanceof Object]: z }) => number => 5;

    expect(get()).toBe(5);
  });

  test("function return type with a class expression in a computed property parameter", () => {
    const get = (): ({ [class Named {}]: y }) => number => 5;

    expect(get()).toBe(5);
  });

  test("function return type with an index signature inside a parameter type", () => {
    const read = (): (x: { [k: string]: number }) => number => (x) => x.a;

    expect(read()({ a: 8 })).toBe(8);
  });

  test("function return type with a mapped type inside a parameter type", () => {
    type Keys = "a";
    const read = (): (x: { [K in Keys]: number }) => number => (x) => x.a;

    expect(read()({ a: 9 })).toBe(9);
  });

  test("function return type with a computed property expression containing a call after in", () => {
    const x = "a";
    const y = { a: 1 };
    const get = (): ({ [x in y && Object(1)]: z }) => number => 5;

    expect(get()).toBe(5);
  });

  test("function return type with a call inside a parameter default", () => {
    const get = (): (x = Object(1)) => number => 5;

    expect(get()).toBe(5);
  });

  test("function return type with a generic instantiation expression in a computed property parameter", () => {
    const Foo = <T>(v: T) => v;
    const K = "a";
    const get = (): ({ [K in Foo<string[]>]: z }) => number => 5;

    expect(get()).toBe(5);
  });

  test("assertion predicate return type with is on the next line and a function type", () => {
    let checked = false;
    const assertFn = (a: unknown): asserts a
      is (x: number) => void => {
      if (typeof a !== "function") {
        throw new Error("not a function");
      }
      checked = true;
    };

    assertFn(() => {});
    expect(checked).toBe(true);
  });

  test("asserts this predicate return type with is on the next line and a function type", () => {
    let called = false;
    const assertThis = (): asserts this
      is (x: number) => void => {
      called = true;
    };

    assertThis();
    expect(called).toBe(true);
  });
});

describe("guards for parenthesized and neighbouring arrow return types", () => {
  test("parenthesized function return type", () => {
    const make = (): ((x: number) => number) => (x) => x * 2;

    expect(make()(4)).toBe(8);
  });

  test("parenthesized union return type", () => {
    const get = (): (number | string) => 42;

    expect(get()).toBe(42);
  });

  test("parenthesized generic type argument return type", () => {
    const arr = (): (Array<number>) => [7];

    expect(arr()[0]).toBe(7);
  });

  test("parenthesized literal return type", () => {
    const lit = (): ("a") => "a";

    expect(lit()).toBe("a");
  });

  test("parenthesized negative literal return type", () => {
    const neg = (): (-1) => -1;

    expect(neg()).toBe(-1);
  });

  test("parenthesized readonly array return type", () => {
    const ro = (): (readonly string[]) => ["ok"];

    expect(ro()[0]).toBe("ok");
  });

  test("parenthesized semicolon-delimited object return type", () => {
    const obj = (): ({ a: number; b: string }) => ({ a: 1, b: "x" });

    expect(obj().b).toBe("x");
  });

  test("parenthesized object return type with an optional property", () => {
    const opt = (): ({ a?: number }) => ({});

    expect(typeof opt()).toBe("object");
  });

  test("parenthesized object return type with an index signature", () => {
    const idx = (): ({ [k: string]: number }) => ({ n: 2 });

    expect(idx().n).toBe(2);
  });

  test("parenthesized mapped return type", () => {
    const mapped = (): ({ [k in keyof { a: number }]: number }) => ({ a: 3 });

    expect(mapped().a).toBe(3);
  });

  test("parenthesized mapped return type with keyof type name", () => {
    const mapped = (): ({ [K in keyof Date]: number }) => ({} as any);

    expect(typeof mapped()).toBe("object");
  });

  test("parenthesized mapped return type with an array suffix key", () => {
    const mapped = (): ({ [K in string[]]: number }) => ({ a: 1 });

    expect(typeof mapped()).toBe("object");
  });

  test("parenthesized mapped return type with a nested array suffix key", () => {
    const mapped = (): ({ [K in string[][]]: number }) => ({ a: 1 });

    expect(typeof mapped()).toBe("object");
  });

  test("parenthesized mapped return type with a generic array suffix key", () => {
    type Box<T> = T;
    const mapped = (): ({ [K in Box<string[]>[]]: number }) => ({} as any);

    expect(typeof mapped()).toBe("object");
  });

  test("parenthesized mapped return type with a conditional type key", () => {
    type A = string;
    type B = number;
    type C = string;
    type D = number;
    const mapped = (): ({ [K in A extends B ? C : D]: number }) => ({} as any);

    expect(typeof mapped()).toBe("object");
  });

  test("parenthesized mapped return type with a leading union bar key", () => {
    const mapped = (): ({ [K in | "a" | "b"]: number }) => ({ a: 1, b: 2 });

    expect(typeof mapped()).toBe("object");
  });

  test("parenthesized mapped return type with a leading intersection ampersand key", () => {
    const mapped = (): ({ [K in & string & "a"]: number }) => ({ a: 1 });

    expect(typeof mapped()).toBe("object");
  });

  test("parenthesized mapped return type with a named tuple key", () => {
    const mapped = (): ({ [K in [a: string, b: number]]: number }) => ({} as any);

    expect(typeof mapped()).toBe("object");
  });

  test("parenthesized mapped return type with an optional tuple key", () => {
    const mapped = (): ({ [K in [string?]]: number }) => ({} as any);

    expect(typeof mapped()).toBe("object");
  });

  test("parenthesized mapped return type with a rest tuple array key", () => {
    const mapped = (): ({ [K in [string, ...number[]]]: number }) => ({} as any);

    expect(typeof mapped()).toBe("object");
  });

  test("parenthesized mapped return type with a semicolon-delimited object type key", () => {
    const mapped = (): ({ [K in { a: number; b: string }]: number }) => ({} as any);

    expect(typeof mapped()).toBe("object");
  });

  test("parenthesized mapped return type with a call-signature object type key", () => {
    const mapped = (): ({ [K in { (): void }]: number }) => ({} as any);

    expect(typeof mapped()).toBe("object");
  });

  test("parenthesized mapped return type with a nested index-signature object type key", () => {
    const mapped = (): ({ [K in { [k: string]: number }]: number }) => ({} as any);

    expect(typeof mapped()).toBe("object");
  });

  test("parenthesized mapped return type with a function type key", () => {
    const mapped = (): ({ [K in () => void]: number }) => ({} as any);

    expect(typeof mapped()).toBe("object");
  });

  test("parenthesized mapped return type with a parameterized function type key", () => {
    const mapped = (): ({ [K in (x: number) => string]: number }) => ({} as any);

    expect(typeof mapped()).toBe("object");
  });

  test("parenthesized mapped return type with a generic function type key", () => {
    const mapped = (): ({ [K in <T>(x: T) => T]: number }) => ({} as any);

    expect(typeof mapped()).toBe("object");
  });

  test("parenthesized mapped return type with a parenthesized void-returning function type key", () => {
    const mapped = (): ({ [K in (() => void)]: number }) => ({} as any);

    expect(typeof mapped()).toBe("object");
  });

  test("parenthesized mapped return type with a constructor type key", () => {
    const mapped = (): ({ [K in new () => object]: number }) => ({} as any);

    expect(typeof mapped()).toBe("object");
  });

  test("parenthesized mapped return type with an abstract constructor type key", () => {
    const mapped = (): ({ [K in abstract new () => object]: number }) => ({} as any);

    expect(typeof mapped()).toBe("object");
  });

  test("parenthesized mapped return type with a generic constructor type key", () => {
    const mapped = (): ({ [K in new <T>() => T]: number }) => ({} as any);

    expect(typeof mapped()).toBe("object");
  });

  test("parenthesized mapped return type with a void type key", () => {
    const mapped = (): ({ [K in void]: number }) => ({} as any);

    expect(typeof mapped()).toBe("object");
  });

  test("parenthesized mapped return type with a template literal type key holding an array suffix", () => {
    const mapped = (): ({ [K in `a-${string[]}`]: number }) => ({} as any);

    expect(typeof mapped()).toBe("object");
  });

  test("parenthesized tuple return type with a rest element", () => {
    const rest = (): ([number, ...string[]]) => [1, "a"];

    expect(rest()[1]).toBe("a");
  });

  test("parenthesized named tuple return type", () => {
    const named = (): ([a: number]) => [4];

    expect(named()[0]).toBe(4);
  });

  test("union with a parenthesized function return type", () => {
    const get = (): string | ((x: number) => number) => (x) => x + 1;

    expect((get() as (x: number) => number)(4)).toBe(5);
  });

  test("async arrow with a function type inside Promise type arguments", async () => {
    const make = async (): Promise<(x: number) => number> => (x) => x * 2;
    const fn = await make();

    expect(fn(5)).toBe(10);
  });

  test("conditional with a parenthesized consequent and a typed arrow alternate", () => {
    const x = 9;
    const pick = (c: boolean) => (c ? (x) : (y: number) => y * 2);

    expect(pick(true)).toBe(9);
    expect((pick(false) as (y: number) => number)(4)).toBe(8);
  });

  test("conditional with a parenthesized consequent and a generic arrow alternate", () => {
    const x = 9;
    const pick = (c: boolean) => (c ? (x) : <T>(y: T) => y);

    expect(pick(true)).toBe(9);
    expect((pick(false) as <T>(y: T) => T)(5)).toBe(5);
  });

  test("conditional with a parenthesized consequent and a curried arrow alternate", () => {
    const x = 9;
    const pick = (c: boolean) => (c ? (x) : (y: number) => (z: number) => y + z);

    expect(pick(true)).toBe(9);
    expect((pick(false) as (y: number) => (z: number) => number)(2)(3)).toBe(5);
  });

  test("conditional with an arrow returning a parenthesized object literal", () => {
    const pick = (c: boolean) => (c ? (l: number) => ({ a: l }) : (l: number) => l * 2);

    expect(pick(true)(3)).toEqual({ a: 3 });
    expect(pick(false)(3)).toBe(6);
  });

  test("parenthesized tuple type nested 65 levels deep with a rest element", () => {
    const get = (): ([[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[...number[]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]) => 1;

    expect(get()).toBe(1);
  });

  test("parenthesized object type nested 65 levels deep with a semicolon-delimited member", () => {
    const get = (): ({a:{a:{a:{a:{a:{a:{a:{a:{a:{a:{a:{a:{a:{a:{a:{a:{a:{a:{a:{a:{a:{a:{a:{a:{a:{a:{a:{a:{a:{a:{a:{a:{a:{a:{a:{a:{a:{a:{a:{a:{a:{a:{a:{a:{a:{a:{a:{a:{a:{a:{a:{a:{a:{a:{a:{a:{a:{a:{a:{a:{a:{a:{a:{a:{a:{b:number;c:string}}}}}}}}}}}}}}}}}}}}}}}}}}}}}}}}}}}}}}}}}}}}}}}}}}}}}}}}}}}}}}}}}}) => 1;

    expect(get()).toBe(1);
  });

  test("assertion predicate return type with is on the next line and a simple type", () => {
    let checked = false;
    const assertStr = (a: unknown): asserts a
      is string => {
      checked = true;
    };

    assertStr("ok");
    expect(checked).toBe(true);
  });
});
