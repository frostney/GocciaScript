/*---
description: >
  An assignment whose value ends in a postfix update of the assigned variable
  stores the old value, converted to a number, as the update gives it.
features: [assignment-operators, BigInt]
---*/

describe("a postfix update assigned to its own variable", () => {
  test("gives the old value", () => {
    let up = 1, down = 1, big = 1n;
    up = up++;
    down = down--;
    big = big++;
    expect([up, down, big]).toEqual([1, 1, 1n]);
  });

  test("gives the old value as a number", () => {
    let text = "5", object = { valueOf: () => 7 }, missing;
    text = text++;
    object = object--;
    missing = missing++;
    expect([text, object, missing]).toEqual([5, 7, NaN]);
  });

  test("throws and keeps the variable when the value is no number", () => {
    const symbol = Symbol("s");
    let value = symbol;
    expect(() => { value = value++; }).toThrow(TypeError);
    expect(value).toBe(symbol);
  });

  test("in the last part of a longer value", () => {
    const pick = (flag, value) => { value = flag ? value++ : 0; return value; };
    const last = (value) => { value = (value++, value++); return value; };
    const nested = (value) => { let other; other = value = value++; return [other, value]; };
    const right = (value) => { value = value > 0 && value--; return value; };
    const inner = (value) => { value = (value = value++) + 1; return value; };
    expect(pick(true, 3)).toBe(3);
    expect(last(3)).toBe(4);
    expect(nested(3)).toEqual([3, 3]);
    expect(right(3)).toBe(3);
    expect(inner(3)).toBe(4);
  });

  test("where the variable is read again before the store", () => {
    const or = (value) => { value = value++ || value; return value; };
    const test = (value) => { value = value++ ? value : 9; return value; };
    const sum = (value) => { value = value++ + value; return value; };
    const list = (value) => { value = [value++, value][1]; return value; };
    expect([or(0), or(-1)]).toEqual([1, -1]);
    expect([test(0), test(-1)]).toEqual([9, 0]);
    expect(sum(3)).toBe(7);
    expect(list(3)).toBe(4);
  });

  test("keeps the updated value when the rest of the value throws", () => {
    const fail = () => { throw new RangeError("no value"); };
    let or = 0, and = 1;
    expect(() => { or = or++ || fail(); }).toThrow(RangeError);
    expect(() => { and = and++ && fail(); }).toThrow(RangeError);
    const caught = (value) => { try { value = value++ || fail(); } catch {} return value; };
    expect([or, and, caught(0)]).toEqual([1, 2, 1]);
  });

  test("on a variable a closure captures", () => {
    let value = 1;
    const read = () => value;
    value = value++;
    expect([value, read()]).toEqual([1, 1]);
  });

  test("in a loop that runs often", () => {
    let value = 1, sum = 0;
    for (const _ of Array.from({ length: 3000 })) { value = value++; sum += value; }
    expect([value, sum]).toEqual([1, 3000]);
  });
});
