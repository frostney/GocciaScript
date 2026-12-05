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

test("a conditional expression after '<' is not read as type arguments", () => {
  const a = 1;
  const b = 2;
  const u = 5;
  const v = 3;

  expect(a < b ? a : u > (v)).toBe(1);
  expect(b < a ? a : u > (v)).toBe(true);
});

test("a conditional expression after '<' with a conditional after the '>' is not read as type arguments", () => {
  const a = 1;
  const b = 2;
  const v = 3;

  expect(a < b ? 1 : 2 > (v) ? 3 : 4).toBe(1);
  expect(b < a ? 1 : 2 > (v) ? 3 : 4).toBe(4);
});

test("a conditional expression with bracketed branches after '<' is not read as type arguments", () => {
  const a = 1;
  const b = 2;
  const u = 5;
  const v = 3;

  expect(a < b ? [a] : {u} > (v)).toEqual([1]);
});

test("a conditional expression after a member access is not read as type arguments", () => {
  const a = 1;
  const b = { c: 2 };
  const v = 3;

  expect(a < b.c ? 1 : 2 > (v)).toBe(1);
});

test("an assertion after '<' is not read as type arguments", () => {
  const a = 1;
  const b = 2;
  const v = 0;

  expect(a < b as number > (v)).toBe(true);
  expect(a < b satisfies number > (v)).toBe(true);
  expect(a < b as const > (v)).toBe(true);
});

test("an assertion in parentheses after '<' is not read as type arguments", () => {
  const a = 1;
  const b = 2;
  const v = 0;

  expect(a < (b as number) > (v)).toBe(true);
});

test("void with an operand after '<' is not read as type arguments", () => {
  const a = 1;
  const low = -1;

  expect(a < void 0 > (low)).toBe(true);
  expect(a < void { a } > (low)).toBe(true);
  expect(a < void a > (low)).toBe(true);
  expect(a < void "s" > (low)).toBe(true);
});

test("a conditional type is a type argument", () => {
  const id = (value) => value;

  expect(id<string extends number ? 1 : 2>(7)).toBe(7);
  expect(id<{ [K in "a"]: K } extends object ? 1 : 2>(8)).toBe(8);
});

test("a mapped type's as clause and a member named as are type arguments", () => {
  const id = (value) => value;

  expect(id<{ [K in "a" as Uppercase<K>]: K }>(9)).toBe(9);
  expect(id<{ as: string, satisfies: number }>(10)).toBe(10);
});

// The mapped type keeps the list from being read as type syntax whole, so the
// token scan decides it.
test("a member on the line after a void return type in an object type is a type argument", () => {
  const id = (value) => value;

  expect(id<{
    f(): void
    g: number
  }, { [K in "a"]: K }>(14)).toBe(14);
});

test("the void type is a type argument", () => {
  const id = (value) => value;

  expect(id<void>(11)).toBe(11);
  expect(id<() => void, void[]>(12)).toBe(12);
  expect(id<void | number, [void, void?]>(13)).toBe(13);
  expect(id<void extends undefined ? 1 : 2>(14)).toBe(14);
});

});
