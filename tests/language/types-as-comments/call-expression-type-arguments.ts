/*---
description: Type arguments on call expressions are parsed and ignored at runtime
features: [types-as-comments]
---*/

describe("call expression type arguments", () => {

test("type arguments on an identifier callee", () => {
  const identity = (value) => value;

  expect(identity<string>("v")).toBe("v");
});

test("type arguments on a member-expression callee", () => {
  const holder = { fn: (value) => value };

  expect(holder.fn<number>(42)).toBe(42);
});

test("a function-typed type argument is erased, not evaluated", () => {
  const holder = { fn: (value) => value };
  const callback = () => Promise.resolve("x");

  expect(holder.fn<() => Promise<string>>(callback)).toBe(callback);
});

test("type arguments on a built-in method call", () => {
  expect(["a", "b"].map<string>((x) => x + "!")[1]).toBe("b!");
});

test("nested type arguments closing on '>>'", () => {
  const nested = ["a"].map<Map<string, number>>((x) => x);

  expect(nested[0]).toBe("a");
});

test("nested type arguments closing on '>>>'", () => {
  const nested = ["a"].map<Map<string, Set<Array<number>>>>((x) => x);

  expect(nested[0]).toBe("a");
});

test("union and intersection type arguments", () => {
  const identity = (value) => value;

  expect(identity<string | number>(1)).toBe(1);
  expect(identity<{ a: 1 } & { b: 2 }>("v")).toBe("v");
});

test("type arguments before a tagged template", () => {
  const tag = (parts) => "tagged:" + parts[0];

  expect(tag<string>`x`).toBe("tagged:x");
});

test("type arguments on a chained call", () => {
  const chain = { first: () => ({ second: (value) => value }) };

  expect(chain.first().second<string>("v")).toBe("v");
});

test("a comparison chain is not read as type arguments", () => {
  const a = 1;
  const b = 2;
  const c = false;

  expect(a < b > c).toBe(true);
});

test("less-than before a parenthesized operand stays relational", () => {
  const a = 1;
  const b = 2;

  expect(a < (b + 1)).toBe(true);
});

test("a logical operator disqualifies the type-argument reading", () => {
  const a = 1;
  const b = 2;
  const c = false;

  expect(a < b && c > (a)).toBe(false);
});

test("an arithmetic operator disqualifies the type-argument reading", () => {
  const a = 1;
  const b = 2;

  expect(a < b - 1).toBe(false);
});

test("a call of a function named is in a for-of head keeps the comparison reading", () => {
  const identity = (value) => value;
  const is = (value) => [value];
  const v = 3;

  // prettier-ignore
  expect(identity < (() => { for (const x of is (v)) {} }) > (v)).toBe(false);
});

test("a long comparison chain compares each pair in turn", () => {
  const chain = (p, q) => p < q < p < q < p < q < p < q < p < q < p < q < p;

  expect(chain(1, 2)).toBe(false);
  expect(chain(3, 2)).toBe(true);
});

test("type arguments after a comparison chain in the same statement", () => {
  const identity = (value) => value;
  const a = 1;
  const b = 2;

  // The probes from the chain's operators fail; the one from the call succeeds.
  expect(a < b < identity<number>(0) < a < b < a < b < a < b).toBe(true);
});

test("type arguments in the statements after a comparison chain", () => {
  const identity = (value) => value;
  const a = 1;
  const b = 2;
  const c = 3;

  const first = a < b < c < a < b < c;
  const second = identity<string>("v");
  const third = identity<Map<string, number>>(c);
  const fourth = a < b < c < a < b < c;

  expect(first).toBe(true);
  expect(second).toBe("v");
  expect(third).toBe(3);
  expect(fourth).toBe(true);
});

test("type arguments in a block after a comparison chain", () => {
  const identity = (value) => value;
  const a = 1;
  const b = 2;
  let seen = null;

  const chain = a < b < a < b < a < b < a < b;
  if (chain) {
    seen = identity<string>(`t${a < b}`);
  }

  expect(seen).toBe("ttrue");
});

describe("a conditional expression after '<' is not read as type arguments", () => {
  const a = 1;
  const b = 2;
  const u = 5;
  const v = 3;

  test("when its condition holds", () => {
    expect(a < b ? a : u > (v)).toBe(1);
  });

  test("when its condition does not hold", () => {
    expect(b < a ? a : u > (v)).toBe(true);
  });

  test("with a conditional after the '>' when its condition holds", () => {
    expect(a < b ? 1 : 2 > (v) ? 3 : 4).toBe(1);
  });

  test("with a conditional after the '>' when its condition does not hold", () => {
    expect(b < a ? 1 : 2 > (v) ? 3 : 4).toBe(4);
  });

  test("with bracketed branches", () => {
    expect(a < b ? [a] : {u} > (v)).toEqual([1]);
  });

  test("after a member access", () => {
    const box = { c: 2 };

    expect(a < box.c ? 1 : 2 > (v)).toBe(1);
  });
});

describe("an assertion after '<' is not read as type arguments", () => {
  const a = 1;
  const b = 2;
  const v = 0;

  test("with as", () => {
    expect(a < b as number > (v)).toBe(true);
  });

  test("with satisfies", () => {
    expect(a < b satisfies number > (v)).toBe(true);
  });

  test("with as const", () => {
    expect(a < b as const > (v)).toBe(true);
  });

  test("in parentheses", () => {
    expect(a < (b as number) > (v)).toBe(true);
  });
});

describe("void with an operand after '<' is not read as type arguments", () => {
  const a = 1;
  const low = -1;

  test("a number", () => {
    expect(a < void 0 > (low)).toBe(true);
  });

  test("an object literal", () => {
    expect(a < void { a } > (low)).toBe(true);
  });

  test("a name", () => {
    expect(a < void a > (low)).toBe(true);
  });

  test("a string", () => {
    expect(a < void "s" > (low)).toBe(true);
  });
});

describe("type arguments read as type syntax whole", () => {
  const id = (value) => value;

  test("a conditional type", () => {
    expect(id<string extends number ? 1 : 2>(7)).toBe(7);
  });

  test("an object type with a member named as", () => {
    expect(id<{ as: string }>(10)).toBe(10);
  });

  test("an object type with a member named satisfies", () => {
    expect(id<{ satisfies: number }>(10)).toBe(10);
  });

  test("the void type", () => {
    expect(id<void>(11)).toBe(11);
  });

  test("a function type that returns void", () => {
    expect(id<() => void>(12)).toBe(12);
  });

  test("an array of void", () => {
    expect(id<void[]>(13)).toBe(13);
  });

  test("void in a union", () => {
    expect(id<void | number>(14)).toBe(14);
  });

  test("void in a tuple", () => {
    expect(id<[void]>(15)).toBe(15);
  });

  test("an optional void in a tuple", () => {
    expect(id<[void?]>(15)).toBe(15);
  });

  test("void as the checked type of a conditional type", () => {
    expect(id<void extends undefined ? 1 : 2>(16)).toBe(16);
  });
});

// A comparison chain that is no type argument list decides the lists inside it
// that would fail as well, and leaves each other list to its own reading.
describe("a negative number in a conditional type after a comparison chain", () => {
  const id = (value) => value;
  const a = 1;
  const b = 2;

  test("in a call's type arguments", () => {
    // prettier-ignore
    const results = [a < b, a, b, a, b, a, b, a, b, a, b, a, b, a, b, a, b, a, b, id<string extends -1 ? 1 : 2>(3)];

    expect(results.pop()).toBe(3);
  });

  test("after a mapped type", () => {
    // prettier-ignore
    const results = [a < b, a, b, a, b, a, b, a, b, a, b, a, b, a, b, a, b, a, b, id<{ [K in "a"]: K } extends object ? -1 : 1>(4)];

    expect(results.pop()).toBe(4);
  });
});

describe("a type predicate after a comparison chain", () => {
  const id = (value) => value;
  const a = 1;
  const b = 2;

  test("whose type is in parentheses", () => {
    // prettier-ignore
    const results = [a < b, a, b, a, b, a, b, a, b, a, b, a, b, a, b, a, b, a, b, id<(x: unknown) => x is (string)>(5)];

    expect(results.pop()).toBe(5);
  });

  test("whose type is a template literal type", () => {
    // prettier-ignore
    const results = [a < b, a, b, a, b, a, b, a, b, a, b, a, b, a, b, a, b, a, b, id<(x: unknown) => x is `ready`>(6)];

    expect(results.pop()).toBe(6);
  });
});

// Words that join or start an expression elsewhere, each beside an index
// signature.
describe("type arguments with as, satisfies, void and in", () => {
  const id = (value) => value;

  test("a type predicate whose type is in parentheses", () => {
    expect(id<(x: unknown) => x is (string), { [key: string]: number }>(19)).toBe(19);
  });

  test("a conditional type whose checked type has an index signature", () => {
    expect(id<{ [key: string]: number } extends object ? 1 : 2>(20)).toBe(20);
  });

  test("a conditional type in a later type argument", () => {
    expect(id<{ [key: string]: number }, string extends number ? 1 : 2>(21)).toBe(21);
  });

  test("a mapped type's as clause", () => {
    expect(id<{ [K in "a" as Uppercase<K>]: K }, { [key: string]: number }>(22)).toBe(22);
  });

  test("a member named as in an object type", () => {
    expect(id<{ as: string }, { [key: string]: number }>(23)).toBe(23);
  });

  test("a member named satisfies in an object type", () => {
    expect(id<{ satisfies: number }, { [key: string]: number }>(24)).toBe(24);
  });

  test("a member on the line after a void return type in an object type", () => {
    expect(id<{
      f(): void
      g: number
    }, { [key: string]: number }>(25)).toBe(25);
  });

  test("void before ','", () => {
    expect(id<void, { [key: string]: number }>(30)).toBe(30);
  });

  test("void before the '[' of an array type", () => {
    expect(id<void[], { [key: string]: number }>(31)).toBe(31);
  });

  test("void before '|'", () => {
    expect(id<void | number, { [key: string]: number }>(32)).toBe(32);
  });

  test("void before '&'", () => {
    expect(id<void & object, { [key: string]: number }>(33)).toBe(33);
  });

  test("void before the ']' of a tuple", () => {
    expect(id<[void], { [key: string]: number }>(34)).toBe(34);
  });

  test("void before the ')' of a parameter list", () => {
    expect(id<(x: void) => number, { [key: string]: number }>(35)).toBe(35);
  });

  test("void before extends", () => {
    expect(id<void extends undefined ? 1 : 2, { [key: string]: number }>(36)).toBe(36);
  });

  test("void before the '?' of a conditional type", () => {
    expect(id<string extends void ? 1 : 2, { [key: string]: number }>(37)).toBe(37);
  });

  test("void before the ':' of a conditional type", () => {
    expect(id<string extends number ? void : 1, { [key: string]: number }>(38)).toBe(38);
  });

  test("void before the '>' that closes the list", () => {
    expect(id<{ [key: string]: number }, void>(39)).toBe(39);
  });

  test("void before '>>'", () => {
    expect(id<{ [key: string]: number }, Array<void>>(40)).toBe(40);
  });

  test("void before '>>>'", () => {
    expect(id<{ [key: string]: number }, Array<Array<void>>>(41)).toBe(41);
  });

  test("void before the default of a type parameter", () => {
    expect(id<{ [key: string]: number }, <T extends void = never>() => T>(42)).toBe(42);
  });

  test("void before a mapped type's as clause", () => {
    expect(id<{ [K in void as string]: K }, { [key: string]: number }>(43)).toBe(43);
  });

  test("a typeof query naming an in property", () => {
    const o = { in: 1 };

    expect(id<{ [key: string]: number }, typeof o.in>(44)).toBe(44);
  });
});

});

describe("type arguments of each type form", () => {
  const id = (value) => value;

  test("a negative number", () => {
    expect(id<-1>(1)).toBe(1);
    expect(id<string, -1 | -2n>(2)).toBe(2);
  });

  test("lists of types in brackets", () => {
    const v = 3;

    expect(id<(a: number) => void>(1)).toBe(1);
    expect(id<[first: string, second?: number]>(2)).toBe(2);
    expect(id<{ x: number }>(3)).toBe(3);
    expect(id<(typeof v)[]>(4)).toBe(4);
    expect(id<new () => object>(5)).toBe(5);
  });

  test("an object type with methods and accessors", () => {
    expect(id<{ read(key: string): number; reset?(): void; map<T>(x: T): T }>(1)).toBe(1);
    expect(id<{ get size(): number; set size(v: number) }>(2)).toBe(2);
    expect(id<{ get(): number; set?: string; readonly: true }>(3)).toBe(3);
  });

  test("an object type with call, construct and index signatures", () => {
    expect(id<{ (x: number): string; <T>(x: T): T }>(1)).toBe(1);
    expect(id<{ new (x: number): object; new <T>(x: T): T }>(2)).toBe(2);
    expect(id<{ readonly [key: string]: number }>(3)).toBe(3);
  });

  test("an object type with a computed name", () => {
    expect(id<{ [Symbol.iterator](): Iterator<string>; ["key"]: 1 }>(1)).toBe(1);
  });

  test("an object type whose next member is named is", () => {
    // prettier-ignore
    expect(id<{ read(): string
      is: boolean }>(1)).toBe(1);
    // prettier-ignore
    expect(id<{ check(): asserts
      key: boolean }>(2)).toBe(2);
  });

  test("a function type with destructured, this and rest parameters", () => {
    expect(id<({ a, b: [c] }: Pair, [d, , ...e]: number[]) => void>(1)).toBe(1);
    expect(id<(this: Date, ...rest: string[]) => asserts this is Date>(2)).toBe(2);
  });

  test("a constrained infer", () => {
    expect(id<string[] extends (infer U extends string)[] ? U : never>(1)).toBe(1);
    expect(id<string extends infer U extends string ? U : never>(2)).toBe(2);
  });

  test("a conditional type as the return type of a function type after extends", () => {
    // prettier-ignore
    expect(id<A extends () => B extends C ? 1 : 2 ? 3 : 4>(1)).toBe(1);
    // prettier-ignore
    expect(id<A extends infer U extends () => B extends C ? 1 : 2 ? U : 4>(2)).toBe(2);
  });

  test("an import type with attributes", () => {
    expect(id<import("./types", { with: { "resolution-mode": "import" } }).Key<string>>(1)).toBe(1);
  });

  test("beside a template literal type with a substitution", () => {
    expect(id<`k-${string}`, -1>(1)).toBe(1);
    expect(id<`k-${string}`, { read(key: string): number; [key: string]: unknown }>(2)).toBe(2);
    expect(id<`k-${string}`, ({ a }: Pair) => void>(3)).toBe(3);
    expect(id<`k-${string}` extends `k-${infer U extends number}` ? U : never>(4)).toBe(4);
  });

  test("types nested more than 32 deep beside a template literal type with a substitution", () => {
    // prettier-ignore
    expect(id<`k-${string}`, [[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[string]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]]>(1)).toBe(1);
  });

  test("a destructured parameter with a computed key", () => {
    expect(id<({ [key]: a, ["b"]: [c], [Symbol.iterator]: d, [-1]: e }: Pair) => void>(1)).toBe(1);
  });

  test("a destructured parameter with a key that an expression computes", () => {
    expect(id<({ [a + b]: [c] }: Pair) => void>(1)).toBe(1);
    expect(id<({ [-a]: c, [f(a, b)]: d, [a ? b : c]: { [a[b + 1]]: e } }: Pair) => void>(2)).toBe(2);
    expect(id<({ [`k-${a / 2}`]: c, [/[}\]]/.source]: d }: Pair) => void>(3)).toBe(3);
    expect(id<({ [key as Map<string, number>]: c, [f<string, number>(a)]: d }: Pair) => void>(4)).toBe(4);
    expect(id<({ [(() => { a; return b; })()]: c }: Pair) => void>(5)).toBe(5);
  });

  test("a destructured parameter with a computed key and no annotation, a '?' or another parameter after it", () => {
    expect(id<({ [a + b]: c }) => void>(1)).toBe(1);
    expect(id<({ [a + b]: c }?: Pair) => void>(2)).toBe(2);
    expect(id<({ [a + b]: c }, { [a - b]: d }: Pair) => void>(3)).toBe(3);
    expect(id<(first: Pair, ...[{ [a + b]: c }]: Pair[]) => void>(4)).toBe(4);
  });

  test("a computed key in a parameter of a constructor type, a generic function type or an object type's method", () => {
    expect(id<new ({ [a + b]: c }: Pair) => void>(1)).toBe(1);
    expect(id<string & (<T>({ [a + b]: c }: T) => void)>(2)).toBe(2);
    expect(id<{ read({ [a + b]: c }: Pair): void; ({ [a + b]: c }: Pair): void }>(3)).toBe(3);
    expect(id<string | (({ [a + b]: c }: Pair) => void)>(4)).toBe(4);
  });

  test("a computed key that holds type arguments with a computed key of their own", () => {
    expect(id<({ [f<({ [a + b]: c }: Pair) => void>(a)]: d }: Pair) => void>(1)).toBe(1);
  });

  test("a computed key that divides after type arguments", () => {
    expect(id<({ [new Set<Pair> / 2]: c }: Pair) => void>(1)).toBe(1);
    expect(id<({ [a as Array<Pair> / 2]: c }: Pair) => void>(2)).toBe(2);
    expect(id<new ({ [new Set<Pair> / 2]: c }: Pair) => void>(3)).toBe(3);
    // The list stands in a parameter's default, which is read more than once.
    expect(((p = id<({ [new Set<Pair> / 2]: c }: Pair) => void>(4)) => p)()).toBe(4);
    expect(((p = id<({ [new Set<Pair> / /[}\]]/g.lastIndex + `${`]${a / id<({ [b / 2]: d }: Pair) => void>(3)}` + /}`/.source}`]: c }: Pair) => void>(5)) => p)()).toBe(5);
  });

  test("a computed key that holds an object type whose members end in semicolons", () => {
    expect(id<({ [(a as { k: string; n: number }).k]: c }: Pair) => void>(1)).toBe(1);
    expect(id<({ [(a satisfies { k: { l: string; m: number }; n: number }).k]: c }: Pair) => void>(2)).toBe(2);
    expect(id<({ [f<{ k: string; n: number }>(a)]: c }: Pair) => void>(3)).toBe(3);
  });

  test("a list in a computed key of an annotation whose last '>' stands before the '='", () => {
    // prettier-ignore
    const grouped: Map<{ [id<(A)[]>(1)]: number }, string>=new Map();
    // prettier-ignore
    const mapped: Map<{ [id<({ [K in T]: V })>(1)]: number }, string>=new Map();
    // prettier-ignore
    const nested: Array<Map<{ [id<({ [a + b]: c }: T) => Array<Array<U>>>(1)]: number }, string>>=[];
    // prettier-ignore
    const read = (given: Map<{ [id<({ [new Set<X> / 2]: c }: T) => void>(1)]: number }, string>=new Map()) => given;

    expect([grouped.size, mapped.size, nested.length, read().size]).toEqual([0, 0, 0, 0]);
  });

  test("a mapped type or an index signature in parentheses, beside a parameter with a key like it", () => {
    expect(id<({ [K in keyof Pair]: string })>(1)).toBe(1);
    expect(id<({ [key: string]: number })[]>(2)).toBe(2);
    expect(id<({ [K in Pair]: ({ [L in K]: string }) })>(3)).toBe(3);
    expect(id<({ [key in holder]: c }: Pair) => void>(4)).toBe(4);
  });

  test("a predicate on a parameter named asserts", () => {
    expect(id<(asserts: unknown) => asserts is string>(1)).toBe(1);
    expect(id<(asserts: unknown) => asserts asserts is string>(2)).toBe(2);
    expect(id<{ check(asserts: unknown): asserts is string }>(3)).toBe(3);
  });

  test("a default right after the type arguments of a type parameter's constraint", () => {
    // prettier-ignore
    expect(id<{ m<T extends Array<number>=number[]>(x: T): T }>(1)).toBe(1);
    // prettier-ignore
    expect(id<{ m<T extends Array<Array<number>>=number[][]>(x: T): T }>(2)).toBe(2);
  });
});
