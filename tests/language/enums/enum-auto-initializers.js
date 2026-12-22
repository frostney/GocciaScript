/*---
description: An enum member without an initializer counts up from the member before it, as in TypeScript
features: [enum-declaration]
---*/

// proposal-enum leaves auto-initializers to a future proposal; GocciaScript
// numbers them as TypeScript does (#1551): 0 for the first member, the
// previous member's value plus one when that value is a Number. A member after
// a literal of another type is a SyntaxError (scripts/test-cli-parser.ts);
// after any other value that is no Number it is a TypeError when the
// declaration runs.

test("members without initializers count from 0", () => {
  enum E { A, B, C }

  expect([...E]).toEqual([["A", 0], ["B", 1], ["C", 2]]);
  expect(E.A).toBe(0);
  expect(E.C).toBe(2);
});

test("a single member without an initializer is 0, with or without a trailing comma", () => {
  enum E { A }
  enum F { A, }

  expect([...E]).toEqual([["A", 0]]);
  expect([...F]).toEqual([["A", 0]]);
});

test("counting goes on from an explicit Number", () => {
  enum E { A = 10, B, C, D = 20, F }

  expect([...E]).toEqual([["A", 10], ["B", 11], ["C", 12], ["D", 20], ["F", 21]]);
});

test("counting goes on from a fraction, a negative number and from zero written as -0", () => {
  enum Fraction { A = 1.5, B }
  enum Negative { A = -1, B, C }
  enum NegativeZero { A = -0, B }

  expect([...Fraction]).toEqual([["A", 1.5], ["B", 2.5]]);
  expect([...Negative]).toEqual([["A", -1], ["B", 0], ["C", 1]]);
  expect(Object.is(NegativeZero.A, -0)).toBe(true);
  expect(NegativeZero.B).toBe(1);
});

test("counting goes on from a Number an initializer computes when the declaration runs", () => {
  const base = 40;
  const next = () => base + 2;
  enum E { A = next(), B, C = base * 2, D }

  expect([...E]).toEqual([["A", 42], ["B", 43], ["C", 80], ["D", 81]]);
});

test("counting goes on from a member that refers to an earlier one", () => {
  enum E { A = 4, B = A * 2, C, D = E.A, F }

  expect([...E]).toEqual([["A", 4], ["B", 8], ["C", 9], ["D", 4], ["F", 5]]);
});

test("counting from a Number that is not an integer or is out of the int32 range", () => {
  enum Big { A = 2 ** 31 - 1, B, C = Number.MAX_SAFE_INTEGER, D }
  enum Special { A = Infinity, B, C = NaN, D }

  expect(Big.B).toBe(2 ** 31);
  expect(Big.D).toBe(Number.MAX_SAFE_INTEGER + 1);
  expect(Special.B).toBe(Infinity);
  expect(Number.isNaN(Special.D)).toBe(true);
});

test("a member without an initializer can follow a string member when the member right before it is a Number", () => {
  enum E { A = "a", B = 5, C }

  expect([...E]).toEqual([["A", "a"], ["B", 5], ["C", 6]]);
});

test("members named by strings and reserved words count like any other", () => {
  enum E { "first one", class, "2", default }

  expect([...E]).toEqual([["first one", 0], ["class", 1], ["2", 2], ["default", 3]]);
});

test("counting at run time goes on from a member whose name binds nothing", () => {
  const five = () => 5;
  const s = "x";
  enum E { "a b" = five(), C }
  enum F { class = five(), C }

  expect(E.C).toBe(6);
  expect(F.C).toBe(6);
  expect(() => {
    enum G { "a b" = s, C }
  }).toThrow(new TypeError("Enum member 'C' has no initializer, and the member before it, 'a b', is not a number"));
});

test("a later initializer can refer to a member that was counted", () => {
  enum E { A, B, C = A + B + 10 }

  expect(E.C).toBe(11);
});

test("a counted member is a non-writable, non-configurable, enumerable own property", () => {
  enum E { A, B }

  expect(Object.getOwnPropertyDescriptor(E, "B")).toEqual({
    value: 1,
    writable: false,
    enumerable: true,
    configurable: false,
  });
  expect(Object.isFrozen(E)).toBe(true);
  expect(Object.getPrototypeOf(E)).toBe(null);
});

test("there is no reverse mapping from a counted value to its name", () => {
  enum E { A, B }

  expect(E[0]).toBe(undefined);
  expect(Object.keys(E)).toEqual(["A", "B"]);
});

test("a member after one whose value is a String computed at run time is a TypeError", () => {
  const text = "a";

  expect(() => {
    enum E { A = text, B }
  }).toThrow(new TypeError("Enum member 'B' has no initializer, and the member before it, 'A', is not a number"));
});

test("a member after one whose value is a Symbol or a BigInt computed at run time is a TypeError", () => {
  const big = 2n;

  expect(() => {
    enum E { A = Symbol("a"), B }
  }).toThrow(TypeError);
  expect(() => {
    enum E { A = -big, B }
  }).toThrow(TypeError);
});

test("a member after one whose value no member may have is a TypeError at that member", () => {
  const ran = [];

  expect(() => {
    enum E { A = (ran.push("A"), {}), B, C = (ran.push("C"), 3) }
  }).toThrow(new TypeError("Enum member 'B' has no initializer, and the member before it, 'A', is not a number"));
  expect(ran).toEqual(["A"]);
});

test("a Number object is no Number to count from", () => {
  expect(() => {
    enum E { A = Object(1), B }
  }).toThrow(new TypeError("Enum member 'B' has no initializer, and the member before it, 'A', is not a number"));
});

test("a declaration run many times counts the same way each time", () => {
  const make = (start) => {
    enum E { A = start, B, C }
    return E;
  };
  const made = Array.from({ length: 2000 }, (_, i) => make(i));

  expect([...made[0]]).toEqual([["A", 0], ["B", 1], ["C", 2]]);
  expect([...made[1999]]).toEqual([["A", 1999], ["B", 2000], ["C", 2001]]);
  expect(() => make("x")).toThrow(TypeError);
});
