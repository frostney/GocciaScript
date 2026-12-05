/*---
description: A private-name membership test is a relational expression, so another relational operator can take it as its left operand
features: [classes, private-fields, pattern-matching]
---*/

// ES2026 §13.10: `RelationalExpression : PrivateIdentifier in ShiftExpression`
// stands beside `RelationalExpression : RelationalExpression < ShiftExpression`.
// Each right operand is chosen so that the result differs from the membership
// test's own value for at least one of the two inputs.
class Marked {
  #mark = 1;

  static below(value) {
    return #mark in value < 1;
  }

  static above(value) {
    return #mark in value > -1;
  }

  static atMost(value) {
    return #mark in value <= 0;
  }

  static atLeast(value) {
    return #mark in value >= 0;
  }

  static isBoolean(value) {
    return #mark in value instanceof Boolean;
  }

  static listed(value, table) {
    return #mark in value in table;
  }

  static chained(value) {
    return #mark in value < 1 < 1;
  }

  static equal(value) {
    return #mark in value < 1 === false;
  }

  static matchesFalse(value) {
    return #mark in value is false;
  }
}

describe("a private-name membership test as a left operand", () => {
  test("of '<'", () => {
    expect(Marked.below(new Marked())).toBe(false);
    expect(Marked.below({})).toBe(true);
  });

  test("of '>'", () => {
    expect(Marked.above(new Marked())).toBe(true);
    expect(Marked.above({})).toBe(true);
  });

  test("of '<='", () => {
    expect(Marked.atMost(new Marked())).toBe(false);
    expect(Marked.atMost({})).toBe(true);
  });

  test("of '>='", () => {
    expect(Marked.atLeast(new Marked())).toBe(true);
    expect(Marked.atLeast({})).toBe(true);
  });

  test("of instanceof", () => {
    expect(Marked.isBoolean(new Marked())).toBe(false);
    expect(Marked.isBoolean({})).toBe(false);
  });

  test("of in", () => {
    expect(Marked.listed(new Marked(), { false: 1 })).toBe(false);
    expect(Marked.listed({}, { false: 1 })).toBe(true);
  });

  test("of a chain of relational operators", () => {
    expect(Marked.chained(new Marked())).toBe(true);
    expect(Marked.chained({})).toBe(false);
  });

  test("of a relational operator inside an equality", () => {
    expect(Marked.equal(new Marked())).toBe(true);
    expect(Marked.equal({})).toBe(false);
  });

  test("of an is match", () => {
    expect(Marked.matchesFalse(new Marked())).toBe(false);
    expect(Marked.matchesFalse({})).toBe(true);
  });
});
