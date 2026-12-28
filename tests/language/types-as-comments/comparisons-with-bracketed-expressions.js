/*---
description: In JavaScript files a list after new between '<' and '> (...)' that holds an expression is a comparison, whatever brackets it is in, unless it is the computed key of an object type's member or of a destructured parameter
features: [types-as-comments]
---*/

// Read as type arguments, each comparison would be a new object instead of the
// boolean it is.
class Comparable {
  valueOf() {
    return 1;
  }
}

describe("a '<' after new that stays relational in JavaScript", () => {
  const b = 2;
  const u = 5;
  const v = 3;

  test("with an expression in parentheses, square brackets or braces", () => {
    // prettier-ignore
    const results = [new Comparable < (b - 1) > (v), new Comparable < [b + 1] > (v), new Comparable < { x: b + 1 } > (v)];

    expect(results).toEqual([false, false, false]);
  });

  test("with an operator that no type has in brackets", () => {
    // prettier-ignore
    const results = [new Comparable < (!b) > (v), new Comparable < (b, u) > (v), new Comparable < (b ? u : v) > (v), new Comparable < [void 0] > (v)];

    expect(results).toEqual([false, false, false, false]);
  });

  test("with a new expression", () => {
    // prettier-ignore
    const results = [new Comparable < new Comparable < u > (v) > (v), new Comparable < (new Comparable()) > (v)];

    expect(results).toEqual([false, false]);
  });

  test("with a call in brackets", () => {
    const f = () => 1;

    // prettier-ignore
    const results = [new Comparable < (f()) > (v), new Comparable < [f()] > (v), new Comparable < { x: f() } > (v)];

    expect(results).toEqual([false, false, false]);
  });

  test("with a call of a property named like a keyword", () => {
    const p = { catch: (f) => 2, default: (q) => 2 };

    // prettier-ignore
    const results = [new Comparable < Array.from([1]) > (v), new Comparable < p.catch(() => 2) > (v), new Comparable < p.default(b) > (v)];

    expect(results).toEqual([false, false, false]);
  });

  test("with an object that has a method, a getter or a spread", () => {
    const p = { x: 1 };

    // prettier-ignore
    const results = [new Comparable < { m() { return 1; } } > (v), new Comparable < { get x() { return 1; } } > (v), new Comparable < { ...p } > (v)];

    expect(results).toEqual([false, false, false]);
  });

  test("with a class expression in a conditional", () => {
    // prettier-ignore
    expect(new Comparable < class extends Comparable {} ? u : v > (v)).toBe(false);
  });

  test("unless what is in the brackets is a type too", () => {
    // prettier-ignore
    expect(new Comparable < (b) > (v)).toBeInstanceOf(Comparable);
    // prettier-ignore
    expect((new Comparable < (b)) > (v)).toBe(false);
  });

  test("unless the expression is an object type's computed key", () => {
    let calls = 0;
    const f = () => {
      calls++;
      return "k";
    };

    // prettier-ignore
    expect(new Comparable < { [f()]: 1 } > (v)).toBeInstanceOf(Comparable);
    expect(calls).toBe(0);
    // prettier-ignore
    expect((new Comparable < { [f()]: 1 }) > (v)).toBe(false);
    expect(calls).toBe(1);
  });

  test("with a comparison in parentheses", () => {
    // prettier-ignore
    expect(new Comparable < (b < u) > (v)).toBe(false);
  });
});
