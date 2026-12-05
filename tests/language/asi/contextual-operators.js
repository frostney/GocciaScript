/*---
description: ASI before a line that starts with is, as or satisfies
features: [automatic-semicolon-insertion, pattern-matching, types-as-comments]
---*/

// The pattern-matching draft restricts `RelationalExpression
// [no LineTerminator here] is MatchPattern`, and TypeScript takes neither `as`
// nor `satisfies` as an operator after a line break, so each word starts a
// statement of its own there. The `as` that names a matched value in a pattern
// follows the same rule.
describe("ASI before is, as and satisfies", () => {
  test("a call of is on the next line is a statement of its own", () => {
    const calls = []
    const is = (n) => { calls.push(n) }
    const value = 5
    is(1)

    expect(value).toBe(5);
    expect(calls).toEqual([1]);
  });

  test("a member call on is on the next line is a statement of its own", () => {
    const calls = []
    const is = { ok: (n) => { calls.push(n) } }
    const value = 5
    is.ok(2)

    expect(value).toBe(5);
    expect(calls).toEqual([2]);
  });

  test("a call of as on the next line is a statement of its own", () => {
    const calls = []
    const as = (n) => { calls.push(n) }
    const value = 5
    as(3)

    expect(value).toBe(5);
    expect(calls).toEqual([3]);
  });

  test("a compound assignment to as on the next line is a statement of its own", () => {
    let as = 1
    const value = 5
    as += 2

    expect(value).toBe(5);
    expect(as).toBe(3);
  });

  test("a call of satisfies on the next line is a statement of its own", () => {
    const calls = []
    const satisfies = (n) => { calls.push(n) }
    const value = 5
    satisfies(4)

    expect(value).toBe(5);
    expect(calls).toEqual([4]);
  });

  test("a call of is on the line after an asserted type is a statement of its own", () => {
    const calls = []
    const is = (n) => { calls.push(n) }
    const value = 5 as number
    is(6)

    expect(value).toBe(5);
    expect(calls).toEqual([6]);
  });

  test("a call of as on the line after an asserted type is a statement of its own", () => {
    const calls = []
    const as = (n) => { calls.push(n) }
    const value = 5 as number
    as(7)

    expect(value).toBe(5);
    expect(calls).toEqual([7]);
  });

  test("a call of is on the line after a match is a statement of its own", () => {
    const calls = []
    const is = (n) => { calls.push(n) }
    const matched = 5 is 5
    is(8)

    expect(matched).toBe(true);
    expect(calls).toEqual([8]);
  });

  test("a call of as on the line after a match is a statement of its own", () => {
    const calls = []
    const as = (n) => { calls.push(n) }
    const matched = 5 is 5
    as(9)

    expect(matched).toBe(true);
    expect(calls).toEqual([9]);
  });

  // The probe that decides whether `(l) : T => l` in a conditional is a
  // return-typed arrow reads on to the end of the arrow's body, which the
  // line break before `as` or `satisfies` ends.
  test("a label named as on the line after an arrow in a conditional's alternate is a statement of its own", () => {
    const l = 7
    const pick = false ? (l) : T => l
    as: { break as }

    expect(pick(3)).toBe(7);
  });

  test("a label named satisfies on the line after an arrow in a conditional's alternate is a statement of its own", () => {
    const l = 7
    const pick = false ? (l) : T => l
    satisfies: { break satisfies }

    expect(pick(3)).toBe(7);
  });

  test("as on the line of its pattern names the matched value", () => {
    const named = []
    const matched = 5 is 5 as value if (named.push(value) > 0)

    expect(matched).toBe(true);
    expect(named).toEqual([5]);
  });

  test("is on the line of its left operand matches", () => {
    const point = { x: 1 }
    const matched = point is { x: 1 }

    expect(matched).toBe(true);
  });

  test("as and satisfies on the line of their operand assert", () => {
    const value = 5 as number satisfies number

    expect(value).toBe(5);
  });
});
