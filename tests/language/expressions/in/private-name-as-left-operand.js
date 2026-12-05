/*---
description: A private-name membership test is a relational expression, so another relational operator can take it as its left operand
features: [classes, private-fields]
---*/

// ES2026 §13.10: `RelationalExpression : PrivateIdentifier in ShiftExpression`
// stands beside `RelationalExpression : RelationalExpression < ShiftExpression`.
class Marked {
  #mark = 1;

  static below(value) {
    return #mark in value < 2;
  }

  static above(value) {
    return #mark in value > 0;
  }

  static atMost(value) {
    return #mark in value <= 0;
  }

  static isBoolean(value) {
    return #mark in value instanceof Boolean;
  }

  static listed(value, table) {
    return #mark in value in table;
  }

  static chained(value) {
    return #mark in value < 2 < 1;
  }

  static equal(value) {
    return #mark in value < 2 === true;
  }
}

describe("a private-name membership test as a left operand", () => {
  test("of '<'", () => {
    expect(Marked.below(new Marked())).toBe(true);
  });

  test("of '>'", () => {
    expect(Marked.above(new Marked())).toBe(true);
    expect(Marked.above({})).toBe(false);
  });

  test("of '<='", () => {
    expect(Marked.atMost(new Marked())).toBe(false);
    expect(Marked.atMost({})).toBe(true);
  });

  test("of instanceof", () => {
    expect(Marked.isBoolean(new Marked())).toBe(false);
  });

  test("of in", () => {
    expect(Marked.listed(new Marked(), { true: 1 })).toBe(true);
    expect(Marked.listed({}, { true: 1 })).toBe(false);
  });

  test("of a chain of relational operators", () => {
    expect(Marked.chained(new Marked())).toBe(false);
  });

  test("of a relational operator inside an equality", () => {
    expect(Marked.equal(new Marked())).toBe(true);
  });
});
