/*---
description: A '(' that belongs to a type stays part of it, in an annotation and in an asserted type, and object type members may sit on lines of their own
features: [types-as-comments]
---*/

class Box {
  value: number;

  constructor(value: number) {
    this.value = value;
  }

  double() {
    return this.value * 2;
  }
}

const shapes = { unit: 1 };

describe("a parenthesis in an annotation's type", () => {
  test("a function type", () => {
    const show: (x: number) => string = (x) => `${x}`;

    expect(show(1)).toBe("1");
  });

  test("a generic function type", () => {
    const same: <T>(x: T) => T = (x) => x;

    expect(same(2)).toBe(2);
  });

  test("a constructor type", () => {
    const make: new (value: number) => Box = Box;

    expect(new make(3).value).toBe(3);
  });

  test("an abstract constructor type with type parameters", () => {
    const make: abstract new <T>(value: T) => object = Box;

    expect(new make(4).value).toBe(4);
  });

  test("an import type", () => {
    let imported: import("shapes").Shape<string> | undefined;

    expect(imported).toBeUndefined();
  });

  test("a query of an import", () => {
    let queried: typeof import("shapes") | undefined;

    expect(queried).toBeUndefined();
  });

  test("a parenthesized type after keyof", () => {
    const key: keyof (Box | { value: number }) = "value";

    expect(key).toBe("value");
  });

  test("a parenthesized type after readonly", () => {
    const list: readonly (string | number)[] = [1, "a"];

    expect(list.length).toBe(2);
  });

  test("a parenthesized type in a type predicate", () => {
    const isText = (x: unknown): x is (string | number) => typeof x === "string";

    expect(isText("a")).toBe(true);
  });

  test("a function type as a type argument", () => {
    const handlers: Array<(x: number) => void> = [];

    expect(handlers.length).toBe(0);
  });

  test("a function type as a labelled tuple member", () => {
    const pair: [first: (x: number) => number, ...rest: (string)[]] = [(x) => x + 1];

    expect(pair[0](1)).toBe(2);
  });

  test("a function type in parentheses as a union member", () => {
    const either: string | ((x: number) => number) = (x) => x * 2;

    expect(either(2)).toBe(4);
  });

  test("a parenthesized infer in a conditional type", () => {
    let item: number[] extends (infer U)[] ? U : never;

    item = 5;

    expect(item).toBe(5);
  });

  test("call, method and construct signatures in an object type", () => {
    let callable:
      | { (x: number): string; m<T>(x: T): void; new (x: number): object; [Symbol.iterator](): Iterator<number> }
      | undefined;

    expect(callable).toBeUndefined();
  });

  test("a template literal type before a method signature in an object type", () => {
    let tagged: { id: `id-${number}`; m(x: number): void } | undefined;

    expect(tagged).toBeUndefined();
  });

  test("a function type that returns void as a type argument", () => {
    const hooks: Array<() => void> = [];

    expect(hooks.length).toBe(0);
  });

  test("a function type that returns void as a parameter's type", () => {
    const run = (hook: () => void): void => hook();
    let ran = false;
    run(() => { ran = true; });

    expect(ran).toBe(true);
  });

  test("type arguments after a member named by a keyword", () => {
    let boxed: Shapes.default<number> | undefined;

    expect(boxed).toBeUndefined();
  });
});

describe("object type members on lines of their own", () => {
  test("properties without a separator", () => {
    const point: {
      x: number
      y: number
    } = { x: 1, y: 2 };

    expect(point.x + point.y).toBe(3);
  });

  test("a call signature on the line after a property", () => {
    let callable: {
      owner: Box
      (x: number): string
    } | undefined;

    expect(callable).toBeUndefined();
  });

  test("get and set accessors", () => {
    let sized: { get size(): number; set size(value: number) } | undefined;

    expect(sized).toBeUndefined();
  });

  test("an accessor after a property with a type", () => {
    let sized: { label: string; get size(): number } | undefined;

    expect(sized).toBeUndefined();
  });

  test("an accessor after a property named get", () => {
    let sized: { get: string, set size(value: number) } | undefined;

    expect(sized).toBeUndefined();
  });

  test("a call signature on the line after a method that returns void", () => {
    let callable: {
      reset(): void
      (x: number): string
    } | undefined;

    expect(callable).toBeUndefined();
  });

  test("a property's type that continues on the next line", () => {
    let callable: {
      owner: Box
        | undefined
      (x: number): string
    } | undefined;

    expect(callable).toBeUndefined();
  });

  test("properties without a separator in an asserted type", () => {
    const point = { x: 1, y: 2 } as {
      x: number
      y: number
    };

    expect(point.x + point.y).toBe(3);
  });

  test("a property on the line after a function-typed property", () => {
    let handler: {
      callback: (x: number) => void
      count: number
    } | undefined;

    expect(handler).toBeUndefined();
  });

  test("an optional method", () => {
    let handler: { reset?(): void } | undefined;

    expect(handler).toBeUndefined();
  });

  test("an index signature on the line after a property", () => {
    let record: {
      size: number
      [key: string]: unknown
    } | undefined;

    expect(record).toBeUndefined();
  });

  test("a method with a computed name on the line after a property", () => {
    let iterable: {
      size: number
      [Symbol.iterator](): unknown
    } | undefined;

    expect(iterable).toBeUndefined();
  });

  test("a call in a computed key", () => {
    let keyed: { [Symbol.for("kind")]: string } | undefined;

    expect(keyed).toBeUndefined();
  });
});

describe("a name spelled like a type operator", () => {
  test("a method on the line after a type query of a name spelled is", () => {
    const is = 1;
    let queried: {
      kind: typeof is
      reset(): void
    } | undefined;

    expect(queried).toBeUndefined();
    expect(is).toBe(1);
  });

  test("a method on the line after a type named declare", () => {
    let declared: {
      kind: declare
      reset(): void
    } | undefined;

    expect(declared).toBeUndefined();
  });

  test("a method on the line after a type named from", () => {
    let sourced: {
      kind: from
      reset(): void
    } | undefined;

    expect(sourced).toBeUndefined();
  });

  test("a type predicate whose type is in parentheses on the next line", () => {
    const isText = (value: unknown): value is
      (string | number) => typeof value !== "object";

    expect(isText("a")).toBe(true);
  });

  test("an abstract constructor type whose new is on the next line", () => {
    let maker: abstract
      new (value: number) => Box = Box;

    expect(new maker(2).double()).toBe(4);
  });
});

describe("a parenthesis in an asserted type", () => {
  test("a function type", () => {
    const double = ((x) => x * 2) as (x: number) => number;

    expect(double(2)).toBe(4);
  });

  test("a generic function type", () => {
    const same = ((x) => x) as <T>(x: T) => T;

    expect(same(5)).toBe(5);
  });

  test("a constructor type", () => {
    const make = Box as new (value: number) => Box;

    expect(new make(6).value).toBe(6);
  });

  test("a generic function type as the first type argument", () => {
    const fns = [(x) => x] as Array<<T>(x: T) => T>;

    expect(fns[0](7)).toBe(7);
  });

  test("a generic method signature in an object type", () => {
    const holder = { m: (x) => x } as { m<T>(x: T): T };

    expect(holder.m(8)).toBe(8);
  });

  test("a parenthesized type after keyof", () => {
    const key = "value" as keyof (Box | { value: number });

    expect(key).toBe("value");
  });

  test("a parenthesized type after readonly", () => {
    const list = [1, "a"] satisfies readonly (string | number)[];

    expect(list.length).toBe(2);
  });

  test("unique before symbol", () => {
    const tag = Symbol("tag") as unique symbol;

    expect(typeof tag).toBe("symbol");
  });

  test("readonly before an array type", () => {
    const list = [1] as readonly number[];

    expect(list[0]).toBe(1);
  });

  test("a query of a member", () => {
    const unit = 1 as typeof shapes.unit;

    expect(unit).toBe(1);
  });

  test("keyof before a type query", () => {
    const key = "unit" as keyof typeof shapes;

    expect(key).toBe("unit");
  });

  test("infer in a conditional type", () => {
    const item = 2 as number extends infer U ? U : never;

    expect(item).toBe(2);
  });

  test("a qualified name", () => {
    const list = [1, 2];
    const same = list as any.length;

    expect(same).toBe(list);
  });

  test("a call of the asserted value in parentheses", () => {
    const double = (x) => x * 2;

    expect((double as (x: number) => number)(4)).toBe(8);
  });

  test("a method call on the asserted value in parentheses", () => {
    const box = new Box(3) as unknown;

    expect((box as Box).double()).toBe(6);
  });
});
