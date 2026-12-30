/*---
description: In TypeScript files a list between '<' and '> (...)' that holds an expression is a comparison, whatever brackets it is in, unless it is a computed key of an object type's member or of a destructured parameter
features: [types-as-comments]
---*/

// Read as type arguments, each comparison would be a call or a construction
// instead of the boolean it is.
const called = () => "called";

class Comparable {
  valueOf() {
    return 1;
  }
}

describe("a '<' after a name that stays relational", () => {
  const a = called;
  const b = 2;
  const u = 5;
  const v = 3;

  test("with an expression in parentheses, square brackets or braces", () => {
    // prettier-ignore
    const results = [a < (b - 1) > (v), a < [b + 1] > (v), a < { x: b + 1 } > (v), a < { x: [b, (b * 2)] } > (v)];

    expect(results).toEqual([false, false, false, false]);
  });

  test("with an operator that no type has in brackets", () => {
    // prettier-ignore
    const results = [a < void [u, v] > (v), a < (!b) > (v), a < (b, u) > (v), a < (b ? u : v) > (v)];

    expect(results).toEqual([false, false, false, false]);
  });

  test("with a new expression", () => {
    // prettier-ignore
    const results = [a < new Comparable < u > (v) > (v), a < (new Comparable()) > (v), a < [new Comparable] > (v)];

    expect(results).toEqual([false, false, false]);
  });

  test("with a call in brackets", () => {
    // prettier-ignore
    const results = [a < (called()) > (v), a < [called()] > (v), a < { x: called() } > (v)];

    expect(results).toEqual([false, false, false]);
  });

  test("with a call of a property named like a keyword", () => {
    const p = { catch: (f) => 2, default: (q) => 2, new: () => 2 };

    // prettier-ignore
    const results = [a < Array.from([1]) > (v), a < p.catch(() => 2) > (v), a < p.default(b) > (v), a < p.new() > (v)];

    expect(results).toEqual([false, false, false, false]);
  });

  test("with an object that has a method, a getter or a spread", () => {
    const p = { x: 1 };

    // prettier-ignore
    const results = [a < { m() { return 1; } } > (v), a < { get x() { return 1; } } > (v), a < { ...p } > (v)];

    expect(results).toEqual([false, false, false]);
  });

  test("with an arrow function whose body is an expression", () => {
    // prettier-ignore
    const results = [a < (() => b + 1) > (v), a < ((x) => { return x + 1; }) > (v)];

    expect(results).toEqual([false, false]);
  });

  test("with '>>', '>>>', '>=', '>>=' or '>>>=' where the list would close", () => {
    const one = 1;
    let shifted = 8;

    // prettier-ignore
    const results = [a < b >> (v), a < b >>> (v), a < b >= (v), one < (shifted >>= (1)), one < (shifted >>>= (1))];

    expect(results).toEqual([false, false, false, true, true]);
  });

  test("with an arrow function that has a default, which no function type has", () => {
    // prettier-ignore
    expect(a < ((x = 1) => b) > (v)).toBe(false);
  });

  test("with an object that has a computed key, in parentheses that no '=>' follows", () => {
    // prettier-ignore
    const results = [a < ({ [b + 1]: u } ? 1 : 2) > (v), a < ({ [b + 1]: u }, b) > (v), a < ({ ["b" in {}]: u }, b) > (v)];

    expect(results).toEqual([false, false, false]);
  });

  test("with an object type whose computed key is an expression, which is a call", () => {
    // TypeScript's parser reads a computed key as an expression, so each list
    // holds a type and the '<' opens type arguments (#3598).
    // prettier-ignore
    const results = [a < { [called()]: 1 } > (v), a < ({ [b + 1]: u }) > (v), a < ({ [b + 1]: [u] }) > (v)];

    expect(results).toEqual(["called", "called", "called"]);
  });

  test("with an arrow function that has a default for what it destructures by a computed key", () => {
    // prettier-ignore
    expect(a < (({ [b + 1]: x } = {}) => b) > (v)).toBe(false);
  });

  test("with a class expression in a conditional", () => {
    // prettier-ignore
    expect(1 < class extends Comparable {} ? u : v > (v)).toBe(false);
    // prettier-ignore
    expect(a < class extends Comparable {} ? u : v > (v)).not.toBe("called");
  });
});

describe("a '<' after new that stays relational", () => {
  const b = 2;
  const u = 5;
  const v = 3;

  test("with an expression in brackets", () => {
    // prettier-ignore
    const results = [new Comparable < (b - 1) > (v), new Comparable < [b + 1] > (v), new Comparable < { x: b + 1 } > (v)];

    expect(results).toEqual([false, false, false]);
  });

  test("with a new expression", () => {
    // prettier-ignore
    expect(new Comparable < new Comparable < u > (v) > (v)).toBe(false);
  });

  test("with a call, whose own type arguments are erased", () => {
    // prettier-ignore
    expect(new Comparable < called < b > (v) > (v)).toBe(false);
  });

  test("with a call of a property named like a keyword", () => {
    // prettier-ignore
    expect(new Comparable < Array.from([1]) > (v)).toBe(false);
  });
});

describe("an assertion on a variable named like a word of the type grammar stays relational", () => {
  const a = called;
  const out = 2;
  const keyof = 2;
  const readonly = 2;
  const v = 3;

  test("after a name", () => {
    // prettier-ignore
    const results = [a < out as number > (v), a < out satisfies number > (v), a < keyof as number > (v), a < readonly as number > (v)];

    expect(results).toEqual([false, false, false, false]);
  });

  test("after new", () => {
    // prettier-ignore
    expect(new Comparable < out as number > (v)).toBe(false);
  });
});
