/*---
description: An index signature in a class body is erased with the class's types, after any modifier TypeScript's parser takes, while a computed member that looks like one stays a member
features: [types-as-comments, class, computed-property-names]
---*/

// TypeScript 5.9.3 reads an index signature where a class member's modifiers
// are followed by a '[' that isUnambiguouslyIndexSignature takes
// (parseClassElement) and erases it. A decorator on one is a SyntaxError
// (scripts/test-cli-parser.ts).

const keyOf = (c: object) => Object.keys(c);

describe("an index signature in a class body", () => {
  test("plain, static, readonly and both, with each key type", () => {
    class C {
      [key: string]: number;
      static [key: string]: unknown;
      readonly [index: number]: string;
      static readonly [s: symbol]: boolean;
      [k: `data-${string}`]: string;
      [k: string | number]: unknown;
    }

    expect(keyOf(new C())).toEqual([]);
    expect(keyOf(C)).toEqual([]);
  });

  test("every modifier TypeScript's parser takes before it", () => {
    abstract class A {
      public [k: string]: unknown;
      protected [k: string]: unknown;
      private [k: string]: unknown;
      declare [k: string]: unknown;
      override [k: string]: unknown;
      abstract [k: string]: unknown;
      accessor [k: string]: unknown;
      async [k: string]: unknown;
      export [k: string]: unknown;
      const [k: string]: unknown;
      in [k: string]: unknown;
      out [k: string]: unknown;
      private static readonly [k: string]: unknown;
      static
      [k: string]: unknown;
    }

    class B extends A {}
    const statics = Object.getOwnPropertyNames(A).filter(
      (name) => !["length", "name", "prototype"].includes(name));

    expect(Object.getOwnPropertyNames(A.prototype)).toEqual(["constructor"]);
    expect(statics).toEqual([]);
    expect(keyOf(new B())).toEqual([]);
  });

  test("the shapes TypeScript's parser reads as one", () => {
    class C {
      [k?: string]: unknown;
      [...k: string[]]: unknown;
      [public k: string]: unknown;
      [static: string]: unknown;
      [k: string];
      [k: string, j: number]: unknown;
    }

    expect(keyOf(new C())).toEqual([]);
  });

  test("ends at ';', ',' or the body's '}'", () => {
    class C {
      [k: string]: unknown, x = 1;
      [j: number]: unknown
      ;
      y = 2;
      [s: symbol]: unknown }

    expect(new C()).toEqual({ x: 1, y: 2 });
  });

  test("in a class expression, an abstract class and with fields after it", () => {
    const E = class Named {
      [k: string]: unknown;
      a = "a";
      static b = "b";
      m(): string {
        return this.a;
      }
    };
    abstract class Shape {
      readonly [name: string]: unknown;
      abstract area(): number;
      side = 2;
    }
    class Square extends Shape {
      area(): number {
        return this.side * this.side;
      }
    }

    expect(new E().m() + E.b).toBe("ab");
    expect(new Square().area()).toBe(4);
  });

  test("the key types can be any type, with nested brackets", () => {
    class C {
      [k: Extract<keyof { a: 1; b: [2] }, string>]: Map<string, Array<<T>(x: T) => T>>;
      [k: string]: { nested: [number, string?] } | ((x: number) => void);
      ok = true;
    }

    expect(new C().ok).toBe(true);
  });

  test("non-ASCII and escaped names", () => {
    class C {
      [schlüssel: string]: number;
      [\u006B: number]: string;
      wert = 1;
    }

    expect(new C().wert).toBe(1);
  });
});

describe("a computed member that looks like an index signature", () => {
  test("keeps its key, evaluated once and in order", () => {
    const order: string[] = [];
    const at = (name: string, value: unknown) => {
      order.push(name);
      return value;
    };
    const a = true;
    class C {
      [at("init", "p") as string]: number = 1;
      [at("cond", a) ? "q" : "r"]: unknown;
      [at("method", "w") as string]() {
        return 3;
      }
      [at("as", "s") as string]: unknown;
      [at("call", "t")]: number = 4;
    }
    const o = new C() as any;

    expect(order).toEqual(["init", "cond", "method", "as", "call"]);
    expect([o.p, o.w(), o.t]).toEqual([1, 3, 4]);
    expect(Object.keys(o)).toEqual(["p", "q", "s", "t"]);
  });

  test("a name alone, a conditional, a method and an assertion", () => {
    const k = "p";
    const a = false;
    const b = "q";
    const c = "r";
    class C {
      [k]: number = 1;
      [a ? b : c]: unknown;
      [b]() {
        return 2;
      }
      [k as string + "2"]: unknown;
    }
    const o = new C() as any;

    expect(Object.keys(o)).toEqual(["p", "r", "p2"]);
    expect(o.q()).toBe(2);
  });
});
