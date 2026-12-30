/*---
description: Arrow functions with return type annotations still parse inside conditional branches once the conditional's ':' disambiguates them from a parenthesized consequent
features: [types-as-comments, conditional, arrow-function, regexp]
---*/

// #1533 made a `(params) : Type =>` head inside a conditional's consequent an
// arrow only when its body is followed by the conditional's ':', which is the
// rule TypeScript's parser uses (allowReturnTypeInArrowFunction). These shapes
// take the arrow reading and must keep working.

describe("return-typed arrows in conditional branches", () => {
  test("return-typed arrow consequent with an arrow alternate", () => {
    const pick = (c: number) => (c ? (x: number): number => x : (y: number) => -y);

    expect(pick(1)(4)).toBe(4);
    expect(pick(0)(4)).toBe(-4);
  });

  test("return types in both branches", () => {
    const pick = (c: number) =>
      c ? (x: number): number => x : (y: number): string => "s" + y;

    expect(pick(1)(4)).toBe(4);
    expect(pick(0)(4)).toBe("s4");
  });

  test("object return type with a parenthesized object body", () => {
    const pick = (c: number) =>
      c ? (x: number): { k: number } => ({ k: x }) : (y: number) => null;

    expect(pick(1)(2)).toEqual({ k: 2 });
    expect(pick(0)(2)).toBe(null);
  });

  test("block body with a return type", () => {
    const pick = (c: number) =>
      c ? (x: number): number => { return x; } : (y: number) => y;

    expect(pick(1)(8)).toBe(8);
  });

  test("async arrow with a return type", async () => {
    const pick = (c: number) => (c ? async (x: number): Promise<number> => x : 0);

    expect(await pick(1)(3)).toBe(3);
    expect(pick(0)).toBe(0);
  });

  test("default and destructured parameters with a return type", () => {
    const pick = (c: number) =>
      c ? (x = 1, { y }: { y: number } = { y: 2 }): number => x + y : 0;

    expect(pick(1)()).toBe(3);
  });

  test("generic arrows in both branches", () => {
    const identity = <T,>(x: T) => x;
    const pick = (c: number) => (c ? <T,>(x: T): T => x : <U,>(y: U) => y);

    expect(identity(1)).toBe(1);
    expect(pick(1)(2)).toBe(2);
    expect(pick(0)("u")).toBe("u");
  });

  test("return-typed arrow in a nested consequent", () => {
    const pick = (a: number, b: number) =>
      a ? b ? (x: number): number => x : (y: number) => 0 : (z: number) => 1;

    expect(pick(1, 1)(6)).toBe(6);
    expect(pick(1, 0)(6)).toBe(0);
    expect(pick(0, 1)(6)).toBe(1);
  });

  test("return-typed arrows nested in arguments, elements and templates", () => {
    const apply = (cb: (v: number) => number): number => cb(5);
    const c = 1;

    expect(c ? apply((x: number): number => x) : 0).toBe(5);
    expect(c ? [(y: number): number => y][0](2) : 0).toBe(2);
    expect(c ? `${((z: number): number => z)(3)}` : "").toBe("3");
  });

  test("return-typed arrow in the alternate", () => {
    const pick = (c: number) => (c ? 0 : (x: number): number => x);

    expect(pick(0)(5)).toBe(5);
  });
});

describe("return-typed arrows in conditional branches with compound assignments", () => {
  test("left shift assignment before a regular expression containing a comma", () => {
    let p = 9;
    const pick = (c: number) =>
      c ? (a: number): number => p <<= /,/.source.length : () => 0;

    expect(pick(1)(0)).toBe(18);
    expect(p).toBe(18);
  });

  test("signed right shift assignment before a regular expression containing a comma", () => {
    let p = -8;
    const pick = (c: number) =>
      c ? (a: number): number => p >>= /,/.source.length : () => 0;

    expect(pick(1)(0)).toBe(-4);
    expect(p).toBe(-4);
  });

  test("unsigned right shift assignment before a regular expression containing a comma", () => {
    let p = -8;
    const pick = (c: number) =>
      c ? (a: number): number => p >>>= /,/.source.length : () => 0;

    expect(pick(1)(0)).toBe(2147483644);
    expect(p).toBe(2147483644);
  });

  test("bitwise AND assignment before a regular expression containing a comma", () => {
    let p = 9;
    const pick = (c: number) =>
      c ? (a: number): number => p &= /,/.source.length : () => 0;

    expect(pick(1)(0)).toBe(1);
    expect(p).toBe(1);
  });

  test("bitwise OR assignment before a regular expression containing a comma", () => {
    let p = 6;
    const pick = (c: number) =>
      c ? (a: number): number => p |= /,/.source.length : () => 0;

    expect(pick(1)(0)).toBe(7);
    expect(p).toBe(7);
  });

  test("bitwise XOR assignment before a regular expression containing a comma", () => {
    let p = 7;
    const pick = (c: number) =>
      c ? (a: number): number => p ^= /,/.source.length : () => 0;

    expect(pick(1)(0)).toBe(6);
    expect(p).toBe(6);
  });

  test("line break before a shift compound assignment in a return-typed arrow body", () => {
    let p = 9;
    const pick = (c: number) =>
      c
        ? (a: number): number =>
            p
            <<= 1
        : () => 0;

    expect(pick(1)(0)).toBe(18);
    expect(p).toBe(18);
  });

  test("line break before a shift compound assignment in a nested conditional alternate", () => {
    let p = 1;
    const pick = (a: number, b: number) =>
      a
        ? b
          ? (x: number): number => x
          : p
            <<= 2
        : 0;

    expect(pick(1, 0)).toBe(4);
    expect(p).toBe(4);
  });

  test("spread before a regular expression containing a comma in a return-typed arrow body", () => {
    const pick = (c: number) =>
      c ? (a: number): string[] => [.../,/.source] : () => [];

    expect(pick(1)(0)).toEqual([","]);
  });

  test("division after a keyword property name in a return-typed arrow body", () => {
    const o = { in: 10 };
    const pick = (c: number) =>
      c ? (a: number): number => o.in / 2 : () => 0;

    expect(pick(1)(0)).toBe(5);
  });

  test("parenthesized consequent before an arrow alternate remains a conditional (guard)", () => {
    const pick = (c: number, a: number) => (c ? (a) : (b: number) => b + 1);

    expect(pick(1, 5)).toBe(5);
    expect(pick(0, 5)(2)).toBe(3);
  });
});

// #3475: the look ahead for the conditional's ':' reads type syntax in the
// body as the parse does, so a ',', '?' or ':' inside it ends nothing.
describe("type syntax with a comma in the body of a return-typed arrow in a conditional", () => {
  const f = (q: unknown, r?: unknown) => [q, r];
  class Box<A, B> {
    value: unknown;

    constructor(value: unknown) {
      this.value = value;
    }
  }

  test("a call's type arguments", () => {
    const pick = (c: boolean) => (c ? (x: number): unknown[] => f<string, number>(x) : 0);

    expect((pick(true) as (x: number) => unknown[])(2)).toEqual([2, undefined]);
    expect(pick(false)).toBe(0);
  });

  test("a new expression's type arguments", () => {
    const pick = (c: boolean) => (c ? (x: number): unknown => new Box<string, number>(x) : 0);
    const made = (pick(true) as (x: number) => Box<string, number>)(3);

    expect(made.value).toBe(3);
  });

  test("the type of an as or satisfies assertion", () => {
    const pick = (c: boolean) => (c ? (x: number): unknown => x as Map<string, number> : 0);
    const also = (c: boolean) => (c ? (x: number): unknown => x satisfies Record<string, number> | number : 0);

    expect((pick(true) as (x: number) => unknown)(4)).toBe(4);
    expect((also(true) as (x: number) => unknown)(5)).toBe(5);
  });

  test("a conditional type in an assertion", () => {
    const pick = (c: boolean) => (c ? (x: number): unknown => x as number extends string ? 1 : 2 : 0);

    expect((pick(true) as (x: number) => unknown)(6)).toBe(6);
  });

  test("a value's type arguments", () => {
    const pick = (c: boolean) => (c ? (x: number): unknown => f<string, number> : 0);

    expect((pick(true) as (x: number) => unknown)(0)).toBe(f);
  });

  test("a generic arrow function's type parameters", () => {
    const pick = (c: boolean) => (c ? (x: number): unknown => <A, B>(y: A, z?: B) => [x, y] : 0);
    const inner = (pick(true) as (x: number) => (y: number) => unknown[])(1);

    expect(inner(2)).toEqual([1, 2]);
  });

  test("in a method's parameter default", () => {
    const a = true;
    class C {
      m(q = a ? (x: number): unknown => x as Map<string, number> : 0) {
        return q;
      }
    }

    expect((new C().m() as (x: number) => unknown)(7)).toBe(7);
  });

  test("in an arrow function's parameter default", () => {
    const a = true;
    const g = (q = a ? (x: number): unknown[] => f<string, number>(x) : 0) => q;

    expect((g() as (x: number) => unknown[])(8)).toEqual([8, undefined]);
  });

  test("in a chain of conditionals", () => {
    const pick = (n: number) =>
      n === 0 ? (x: number): unknown => f<string, number>(x)
        : n === 1 ? (x: number): unknown => x as Map<string, number>
          : (x: number): unknown => new Box<string, number>(x);

    expect((pick(0) as (x: number) => unknown)(1)).toEqual([1, undefined]);
    expect((pick(1) as (x: number) => unknown)(2)).toBe(2);
    expect(((pick(2) as (x: number) => Box<string, number>)(3)).value).toBe(3);
  });

  test("after an asserted type, a '<' in a case label is a comparison, as it was", () => {
    const seen: string[] = [];
    const c = 0, x = 5, b = 2, d = 3;
    switch (false) {
      case c ? (x): T => x as any < b, c > (d) : seen.push("as");
    }
    switch (false) {
      case c ? (x): T => x satisfies number < b, c > (d) : seen.push("satisfies");
    }

    expect(seen).toEqual(["as", "satisfies"]);
  });

  test("after a postfix update, a '<' in a case label keeps the reading it had", () => {
    const seen: string[] = [];
    let c = 0, x = 5, b = 2, d = 3;
    switch (true) {
      case c ? (x): T => x++ < b, c > (d) : seen.push("case");
      default:
        seen.push("default");
    }

    expect(seen).toEqual(["default"]);
  });
});

// Whatever a return-typed arrow's body holds, the scan over it finds where
// the body ends, so the arrow is taken in a conditional's consequent as
// outside one: type arguments before a division (#3549), a class
// expression's type parameters and heritage (#3565), and nested
// conditionals or long comparison chains (#3553).
describe("return-typed arrow bodies the scan reads to their end", () => {
  const a = true, b = 2;
  class Box<T> { valueOf() { return 8; } }
  class Base<T, U> {}
  const f = <T,>(x: T) => x;

  test("an asserted type before a division", () => {
    const v = a ? (x): number => (x as Array<number> / 2) : b;

    expect((v as (x: number) => number)(4)).toBe(2);
  });

  test("a new expression with type arguments before a division", () => {
    const v = a ? (x): number => (new Box<number> / 2) : b;

    expect((v as (x: number) => number)(4)).toBe(4);
  });

  test("a class expression with type parameters or a generic heritage", () => {
    const p = a ? (x): unknown => class<A, B> {} : 0;
    const q = a ? (x): unknown => class extends Base<number, string> {} : 0;
    const r = a ? (x): unknown => new class<A, B> { k = 1; } : 0;
    const s = a ? (x): unknown => class C<A> extends Base<A, A> implements I<A>, J {} : 0;

    expect(typeof (p as () => unknown)()).toBe("function");
    expect(typeof (q as () => unknown)()).toBe("function");
    expect(((r as () => { k: number })()).k).toBe(1);
    expect(typeof (s as () => unknown)()).toBe("function");
  });

  test("a class expression whose superclass is in parentheses", () => {
    const x = 2;
    const p = a ? (y): unknown => class<A, B> extends (x as Array<number> / 2) {} : 0;
    const q = a ? (y): unknown =>
      class<A, B> extends (x as Array<number> / 2) {} : 0;
    const r = a ? (y): unknown => class extends (a ? (z): unknown => class {} : 1) {} : 0;

    expect(typeof p).toBe("function");
    expect(typeof q).toBe("function");
    expect(typeof r).toBe("function");
  });

  test("a class expression whose superclass is a class expression", () => {
    const p = a ? (y): unknown => class extends class { k = 1; }
    {} : 0;

    expect(new ((p as () => new () => { k: number })())().k).toBe(1);
  });

  test("a chain of comparisons", () => {
    const n = 1;
    const v = a ? (x): boolean => n < n < n < n < b : 0;

    expect((v as () => boolean)()).toBe(true);
  });

  test("return-typed arrows nested in each other's consequents", () => {
    const c = true;
    const v = c ? (p): unknown => c ? (q): unknown => c ? (r): number => 7 : 1 : 2 : 3;
    const inner = ((v as () => unknown)() as () => unknown)() as () => number;

    expect(inner()).toBe(7);
  });

  test("a parenthesized consequent before an alternate that no return type starts", () => {
    const c = 1, d = 1, x = 5;
    const v = c ? d ? ({ a: 1 }) : async () => x : (q: number): number => q;
    const w = c ? 0 : d ? ({ a: 1 }) : async () => x;

    expect(v).toEqual({ a: 1 });
    expect(w).toBe(0);
  });

  test("an asserted value divided in a template's substitution", () => {
    const x = 4;
    const v = a ? (y): string => `${x as Array<number> / 2}` : 0;
    const w = a ? (y): unknown => `a${x as Array<number> / 2}b${a ? (z): number => x / 2 : 1}` : 0;

    expect((v as () => string)()).toBe("2");
    expect(((w as () => string)()).startsWith("a2b")).toBe(true);
  });

  test("templates, regular expressions and generic calls in the body", () => {
    const v = a ? (x): unknown => [`${f<number>(1)}`, /a:b/.test("a:b"), f<string>("c")] : 0;

    expect((v as () => unknown)()).toEqual(["1", true, "c"]);
  });
});

describe("a type operator at the end of a line in a nested return-typed arrow", () => {
  // The scan that finds where the outer arrow's body ends reads on across the
  // line break after the operator, as the parse does in the inner return type.
  type T = { a: number };
  const o = { a: 1 };
  const c = 1, a = 2;

  test("keyof", () => {
    const v = c ? (p): unknown => c ? (q): keyof
      T => a : 1 : 2;

    expect(((v as () => () => number)())()).toBe(2);
  });

  test("keyof typeof", () => {
    const v = c ? (p): unknown => c ? (q): keyof typeof
      o => a : 1 : 2;

    expect(((v as () => () => number)())()).toBe(2);
  });

  test("unique", () => {
    const v = c ? (p): unknown => c ? (q): unique
      symbol => a : 1 : 2;

    expect(((v as () => () => number)())()).toBe(2);
  });

  test("readonly", () => {
    const v = c ? (p): unknown => c ? (q): readonly
      number[] => [a] : 1 : 2;

    expect(((v as () => () => number[])())()).toEqual([2]);
  });

  test("infer", () => {
    const v = c ? (p): unknown => c ? (q): T extends Array<infer
      U> ? U : never => a : 1 : 2;

    expect(((v as () => () => number)())()).toBe(2);
  });

  test("is", () => {
    const v = c ? (p): unknown => c ? (q): q is
      string => a : 1 : 2;

    expect(((v as () => () => number)())()).toBe(2);
  });
});

// In a consequent the probe at `(a)` reads what follows its ':' as a return
// type, and a later probe goes on where an earlier read ended (ADR 0390). The
// chain, the long return types and the block are long enough for a later read
// to take what an earlier one kept; the first and third cases show what must
// stay as it was.
describe("return types read once across a chain or a block (#2884, #3074)", () => {
  test("a return type with type arguments across lines stays one", () => {
    const c = true;
    const f = (a): Map<
      string, number> => a;
    const g = c ? (a): Map<
      string, number> => a : null;

    expect(f(1)).toBe(1);
    expect(g(2)).toBe(2);
  });

  test("a chain of parenthesized consequents ending in an arrow", () => {
    const c = false, a = 1;
    const f = c ? (a) : c ? (a) : c ? (a) : c ? (a) : c ? (a) : c ? (a) : c ? (a) : c ? (a) : (y) => y + 1;

    expect(f(2)).toBe(3);
  });

  test("return-typed arrows nested in consequents", () => {
    const c = true;
    const f = c ? (a): unknown => (c ? (a): unknown => (c ? (a): unknown => (c ? (a): unknown => (c ? (a): unknown => (
      c ? (a): unknown => (a) : null) : null) : null) : null) : null) : null;

    expect([1, 2, 3, 4, 5, 6].reduce((g, x) => g(x), f)).toBe(6);
  });

  test("an arrow taken after a long return type an earlier read went over", () => {
    const c = true, k = false, a = 1;
    const f = k ? (a) : c ? (b): { a: string, b: string, c: string, d: string, e: string,
      f: Map<string, Array<number>>, g: (x: number) => void } => b : null;

    expect(f(7)).toBe(7);
  });

  test("an arrow whose long return type holds a default an earlier read kept", () => {
    const c = true, k = false, a = 1;
    const f = k ? (a) : (c ? (b): { a: string, b: string, c: string, d: string, e: string,
      f: (x = 1) => void } => b : null);

    expect(f(8)).toBe(8);
  });

  // The type after `q:` nests 33 generic function type heads, one past the
  // limit of a single look; a later look reads it once the inner heads are known.
  test("an arrow whose return type holds heads nested past the limit of one look", () => {
    const k = false, c = true, a = 1;
    const v = k ? (a) : c ? (a): [{ a: x, b: x, c: x, d: x, e: x }, (q: A<<T extends A<<T extends A<<T extends A<<T extends A<<T extends A<<T extends A<<T extends A<<T extends A<<T extends A<<T extends A<<T extends A<<T extends A<<T extends A<<T extends A<<T extends A<<T extends A<<T extends A<<T extends A<<T extends A<<T extends A<<T extends A<<T extends A<<T extends A<<T extends A<<T extends A<<T extends A<<T extends A<<T extends A<<T extends A<<T extends A<<T extends A<<T extends A<<T extends A<x>>(x: T) => T>>(x: T) => T>>(x: T) => T>>(x: T) => T>>(x: T) => T>>(x: T) => T>>(x: T) => T>>(x: T) => T>>(x: T) => T>>(x: T) => T>>(x: T) => T>>(x: T) => T>>(x: T) => T>>(x: T) => T>>(x: T) => T>>(x: T) => T>>(x: T) => T>>(x: T) => T>>(x: T) => T>>(x: T) => T>>(x: T) => T>>(x: T) => T>>(x: T) => T>>(x: T) => T>>(x: T) => T>>(x: T) => T>>(x: T) => T>>(x: T) => T>>(x: T) => T>>(x: T) => T>>(x: T) => T>>(x: T) => T>>(x: T) => T>) => x] => 1 : 2;

    expect(typeof v).toBe("function");
  });

  test("comparisons after a conditional's ':', then a block with an assignment", () => {
    let r, c = 0, a = 2, d = 3, e = 4;
    r = c ? (a) : d < e;
    r = c ? (a) : d < e;
    r = c ? (a) : d < e;
    r = c ? (a) : d < e;
    r = c ? (a) : d < e;
    r = c ? (a) : d < e;
    r = c ? (a) : d < e;
    r = c ? (a) : d < e;
    expect(r).toBe(true);
    if (c === 0) { r = d << e; }
    expect(r).toBe(48);
    { r = c ? (a) : d > e; }
    expect(r).toBe(false);
  });
});

// The probe reads a type after the first `:`. Here that "type" is the
// alternate's own conditional, whose arrow function has a parameter default
// (#3786).
describe("a conditional in another's alternate whose arrow function has a parameter default", () => {
  const c: any = 1;

  test("with a return type", () => {
    const f: any = !c ? (c) : c ? (x = 2): number => x : 1;
    const g: any = !c ? (c) : c ? ({ x = 2 }): number => x : 1;
    const h: any = !c ? (c) : c as any ? (x = 2): number => x : 1;
    const k: any = !c ? (c) : ((v: any) => v)(c) ? (x = 2): number => x : 1;

    expect(f()).toBe(2);
    expect(g({})).toBe(2);
    expect(h()).toBe(2);
    expect(k()).toBe(2);
  });

  test("of an async arrow function", async () => {
    const f: any = !c ? (c) : c ? async (x = 2): Promise<number> => x : 1;

    expect(await f()).toBe(2);
  });

  test("in a function type the arrow function returns (guard)", () => {
    const f: any = c ? (x: any): (y = 2) => any => x : 1;

    expect(f(Math.abs)).toBe(Math.abs);
  });
});
