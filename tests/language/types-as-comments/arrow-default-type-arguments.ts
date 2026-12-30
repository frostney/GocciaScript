/*---
description: Type arguments, assertions, and return types with commas inside arrow function parameter defaults parse as in methods and calls
features: [types-as-comments, arrow-function, default-parameters]
---*/

class Box<K = unknown, V = unknown> {
  v: number;
  size: number;
  constructor(v: number = 99) {
    this.v = v;
    this.size = 7;
  }
  valueOf(): number {
    return 10;
  }
}

describe("multi-argument type syntax in arrow parameter defaults", () => {
  const a = true;
  const b = 1;
  const c = 4;
  const d = 2;
  const e = 3;
  const f = (x: unknown) => x;
  const tag = (parts: readonly string[]) => "tag:" + parts[0];
  const ns = { Box };

  describe("issue #2833 primary forms", () => {
    test("new expression with two type arguments", () => {
      const r = ((q = new Map<string, number>()) => q)();

      expect(r instanceof Map).toBe(true);
    });

    test("generic call with two type arguments", () => {
      const r = ((q = f<string, number>(1)) => q)();

      expect(r).toBe(1);
    });

    test("as assertion with two type arguments", () => {
      const r = ((q = b as Map<string, number>) => q)();

      expect(r).toBe(1);
    });

    test("satisfies assertion with two type arguments", () => {
      const r = ((q = b satisfies Record<string, number>) => q)();

      expect(r).toBe(1);
    });

    test("nested arrow return type with two type arguments", () => {
      const r = ((q = (b): Map<string, number> => d) => q)();

      expect(r(0)).toBe(2);
    });

    test("conditional with nested arrow return type having two type arguments", () => {
      const r = ((q = a ? (b, c): Map<string, number> => d : e) => q)();

      expect(r(0, 1)).toBe(2);
    });

    test("nested arrow return type with nested angle brackets closing on >>", () => {
      const r = ((q = (b): Promise<Map<string, number>> => d) => q)();

      expect(r(0)).toBe(2);
    });

    test("nested arrow return type with union after two type arguments", () => {
      const r = ((q = (b): Record<string, number> | null => d) => q)();

      expect(r(0)).toBe(2);
    });

    test("default with two type arguments before another parameter", () => {
      const r = ((q = (b): Map<string, number> => d, z = 1) => [q(0), z])();

      expect(r).toEqual([2, 1]);
    });

    test("default with two type arguments after another parameter", () => {
      const r = ((p, q = a ? (b): Map<string, number> => d : e) => [p, q(0)])(0);

      expect(r).toEqual([0, 2]);
    });

    test("async arrow with default containing nested arrow return type", async () => {
      const r = await (async (q = (b): Map<string, number> => d) => q)();

      expect(r(0)).toBe(2);
    });
  });

  describe("issue #2833 control forms", () => {
    test("single type argument in conditional nested arrow return type", () => {
      expect(((q = a ? (b): Array<number> => d : e) => q)()(0)).toBe(2);
    });

    test("tuple return type in conditional nested arrow", () => {
      const tuple: [string, number] = ["a", 2];

      expect(((q = a ? (b): [string, number] => tuple : e) => q)()(0)).toEqual(["a", 2]);
    });

    test("object return type with commas in conditional nested arrow", () => {
      expect(((q = a ? (b): { x: string, y: number } => d : e) => q)()(0)).toBe(2);
    });

    test("function return type with commas in conditional nested arrow", () => {
      const handler = (_x: string, _y: number) => {};

      expect(((q = a ? (b): (x: string, y: number) => void => handler : e) => q)()(0)).toBe(handler);
    });

    test("two type arguments in nested arrow parameter annotation", () => {
      expect(((q = a ? (b: Map<string, number>) => d : e) => q)()(0)).toBe(2);
    });

    test("two type arguments in outer parameter annotation", () => {
      expect(((q: Map<string, number> = b) => q)()).toBe(1);
    });

    test("parenthesized nested arrow in default", () => {
      expect(((q = ((b): Map<string, number> => d)) => q)()(0)).toBe(2);
    });

    test("array-wrapped nested arrow in default", () => {
      expect(((q = [(b): Map<string, number> => d]) => q)()[0](0)).toBe(2);
    });

    test("destructuring property default with nested arrow return type", () => {
      expect((({ q = a ? (b): Map<string, number> => d : e }) => q)({})(0)).toBe(2);
    });

    test("array destructuring default with nested arrow return type", () => {
      const [q = a ? (b): Map<string, number> => d : e] = [];

      expect(q(0)).toBe(2);
    });

    test("standalone conditional with return-typed arrow", () => {
      const r = a ? (b): Map<string, number> => d : e;

      expect(r(0)).toBe(2);
    });

    test("class method default with nested arrow return type", () => {
      class C {
        m(q = (b): Map<string, number> => d) {
          return q;
        }
      }

      expect(new C().m()(0)).toBe(2);
    });

    test("object method default with nested arrow return type", () => {
      const o = {
        m(q = (b): Map<string, number> => d) {
          return q;
        },
      };

      expect(o.m()(0)).toBe(2);
    });

    test("async nested arrow with tuple type argument in default", async () => {
      const fn = ((q = async (b): Promise<[string, number]> => d) => q)();

      expect(await fn(0)).toBe(2);
    });
  });

  describe("parameter positions and outer arrow shapes", () => {
    test("annotated parameter with default holding two type arguments", () => {
      const fn = (q: Box<string, number> = new Box<string, number>(5)) => q.v;

      expect(fn()).toBe(5);
    });

    test("destructured object parameter default with two type arguments", () => {
      const fn = ({ v } = new Box<string, boolean>(42)) => v;

      expect(fn()).toBe(42);
    });

    test("destructured object parameter with annotation and default", () => {
      const fn = ({ v }: { v: number } = new Box<string, boolean>(17)) => v;

      expect(fn()).toBe(17);
    });

    test("destructured array parameter default with two type arguments", () => {
      const fn = ([v] = f<string, number>([33])) => v;

      expect(fn()).toBe(33);
    });

    test("arrow inside a default of an arrow", () => {
      const fn = (
        outer = (inner = new Box<string, number>(8)) => inner.v,
      ) => outer();

      expect(fn()).toBe(8);
    });

    test("outer arrow with return type annotation", () => {
      const fn = (
        cache = new Map<string, number>(),
        fallback = f<string, number>(2),
      ): number => cache.size + fallback;

      expect(fn()).toBe(2);
    });

    test("async arrow with multiple default forms", async () => {
      const fn = async (
        box = new Box<string, number>(4),
        val = b as Map<string, number>,
      ): Promise<number> => box.v + val;

      expect(await fn()).toBe(5);
    });

    test("generic arrow and async generic arrow inside defaults", async () => {
      const fn1 = ((q = <T, U>(x: T, y: U): Map<T, U> => x) => q)();
      const fn2 = ((q = async <T, U>(x: T, y: U): Promise<Map<T, U>> => x) => q)();

      expect(fn1(7, 8)).toBe(7);
      expect(await fn2(9, 10)).toBe(9);
    });

    test("generic class expression and heritage type arguments inside defaults", () => {
      const C1 = ((q = class Local<T, U> {}) => q)();
      const C2 = ((q = class Sub extends Box<string, number> {}) => q)();

      expect(typeof C1).toBe("function");
      expect(new C2(12).v).toBe(12);
    });
  });

  describe("complex type argument lists", () => {
    test("three and four type arguments", () => {
      expect(((q = new Box<string, number, boolean>(3)) => q.v)()).toBe(3);
      expect(((q = f<string, number, boolean, symbol>(4)) => q)()).toBe(4);
    });

    test("nested type arguments closing on >> and >>>", () => {
      expect(((q = new Box<string, Map<string, number>>(5)) => q.v)()).toBe(5);
      expect(((q = new Box<string, Set<Map<string, number>>>(6)) => q.v)()).toBe(6);
      expect(((q = f<string, Set<Map<string, number>>>(7)) => q)()).toBe(7);
      expect(((q = b as Record<string, Set<Map<string, number>>>) => q)()).toBe(1);
    });

    test("function type, object type with commas, tuple, and conditional type arguments", () => {
      expect(((q = f<string, (x: string, y: number) => void>(11)) => q)()).toBe(11);
      expect(((q = f<string, { x: string, y: number }>(12)) => q)()).toBe(12);
      expect(((q = f<string, [string, number]>(13)) => q)()).toBe(13);
      expect(((q = f<string, string extends number ? 1 : 2>(14)) => q)()).toBe(14);
      expect(((q = new Box<string, (x: string, y: number) => void>(15)) => q.v)()).toBe(15);
      expect(((q = new Box<string, { x: string, y: number }>(16)) => q.v)()).toBe(16);
      expect(((q = new Box<string, [string, number]>(17)) => q.v)()).toBe(17);
      expect(((q = new Box<string, string extends number ? 1 : 2>(18)) => q.v)()).toBe(18);
    });

    test("string literal types holding > or , and template literal types", () => {
      expect(((q = new Box<">", ",">(21)) => q.v)()).toBe(21);
      expect(((q = f<">", ",">(22)) => q)()).toBe(22);
      expect(((q = b as Map<">", ",">) => q)()).toBe(1);
      expect(((q = (x): Map<">", ","> => d) => q(0))()).toBe(2);
      expect(((q = f<string, `k-${number}`>(23)) => q)()).toBe(23);
      expect(((q = new Box<string, `k-${number}`>(24)) => q.v)()).toBe(24);
    });

    test("import type with two type arguments in an assertion default", () => {
      expect(((q = b as import("m")<string, number>) => q)()).toBe(1);
    });

    test("parenthesized and member new callees with two type arguments", () => {
      expect(((q = new (Box)<string, number>(31)) => q.v)()).toBe(31);
      expect(((q = new (Box)<string, number>) => q.v)()).toBe(99);
      expect(((q = new ns.Box<string, number>(32)) => q.v)()).toBe(32);
    });
  });

  describe("followers after type arguments", () => {
    test("call, member after call, non-null after call, and tagged template", () => {
      expect(((q = new Box<string, number>().size) => q)()).toBe(7);
      expect(((q = new Box<string, number>()!.size) => q)()).toBe(7);
      expect(((q = f<string, number>({ x: 4 }).x) => q)()).toBe(4);
      expect(((q = f<string, number>({ x: 4 })!.x) => q)()).toBe(4);
      expect(((q = tag<string, number>`hi`) => q)()).toBe("tag:hi");
    });

    test("bare new with type arguments followed by comma, closing paren, line break, or operator", () => {
      expect(((q = new Box<string, number>) => q.v)()).toBe(99);
      expect(((q = new Box<string, number>, z = 1) => q.v + z)()).toBe(100);
      expect(((q = new Box<string, number>
      ) => q.v)()).toBe(99);
      expect(((q = new Box<string, number> / 2) => q)()).toBe(5);
      expect(((q = new Box<string, number> * 2) => q)()).toBe(20);
      expect(((q = new Box<string, number> === null) => q)()).toBe(false);
      expect(((q = new Box<string, number> && 5) => q)()).toBe(5);
      expect(((q = new Box<string, number> ? 5 : 6) => q)()).toBe(5);
      expect(((q = new Box<string, number> as any) => q.v)()).toBe(99);
      expect(((q = new Box<string, number> satisfies any) => q.v)()).toBe(99);
    });

    test("assertion with two type arguments followed by operators, non-null, or line break", () => {
      expect(((q = b as Map<string, number> + 1) => q)()).toBe(2);
      expect(((q = b as Map<string, number> / 2) => q)()).toBe(0.5);
      expect(((q = b as Map<string, number> >= 0) => q)()).toBe(true);
      expect(((q = b as Map<string, number>>= 0) => q)()).toBe(true);
      expect(((q = b as Map<string, number>!) => q)()).toBe(1);
      expect(((q = b as Map<string, number>
      ) => q)()).toBe(1);
    });
  });

  describe("a parenthesis before a conditional's colon in a default", () => {
    test("a parenthesized branch before an arrow function's branch is no parameter list", () => {
      const noParameters = ((q = a ? (b) : () => b < c ? (): number => d : e) => q)();
      const annotated = ((q = a ? (b) : (x: number) => b < c ? (): number => d : e) => q)();
      const pattern = ((q = a ? (b) : ({ v }: any) => b < c ? (): number => d : e) => q)();

      expect([noParameters, annotated, pattern]).toEqual([1, 1, 1]);
    });

    test("a call's branch before another conditional with a return-typed arrow", () => {
      const q = ((q = a ? f(b) : c ? (p: number): Map<string, number> => d : e) => q)();

      expect(q).toBe(1);
    });

    test("an arrow function's branch that holds a regular expression or a template", () => {
      const no = false;
      const u = 1;
      const f = (q = no ? (u) : (x: number) => /x>y/) => q;
      const g = (q = no ? (u) : ({ v }) => `<${v}>`) => q;
      expect(String(f()(1))).toBe("/x>y/");
      expect(g()({ v: 2 })).toBe("<2>");
    });
  });

  describe("comparisons keep their reading", () => {
    test("two parameters with relational comparisons stay two parameters", () => {
      const fn = (q = a < b, z = c > d) => [q, z];

      expect(fn()).toEqual([false, true]);
    });

    test("two parameters with parenthesized right-hand comparison stay two parameters", () => {
      const fn = (q = a < b, z = c > (d)) => [q, z];

      expect(fn()).toEqual([false, true]);
    });

    test("relational comparison followed by an uninitialized parameter stays two parameters", () => {
      const fn = (q = a < b, z) => [q, z];

      expect(fn(undefined, 9)).toEqual([false, 9]);
    });

    test("a member named class or function is compared with <", () => {
      const o = { class: 1, function: (n: number): number => n };
      const compareClass = (q: boolean = o.class < 2) => q;
      const compareCall = (q = o.function(3) < 2, z = new Map<string, number>()) => [q, z.size];
      const castMember = (q = o.class as Map<string, number> | number) => q;

      expect(compareClass()).toBe(true);
      expect(compareCall()).toEqual([false, 0]);
      expect(castMember()).toBe(1);
    });

    test("f < b, c > (d) parses as a generic call in TypeScript", () => {
      const fn = (q = f < b, c > (d)) => q;

      expect(fn()).toBe(2);
    });
  });
});
