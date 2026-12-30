/*---
description: >
  An assignment whose value ends in a postfix update of the assigned variable
  stores the old value, converted to a number or a BigInt, as the update
  gives it.
features: [assignment-operators, BigInt]
---*/

const fail = () => { throw new RangeError("no value"); };

describe("a postfix update assigned to its own variable", () => {
  test.each([
    ["x = x++", (x) => { x = x++; return x; }, 1, 1],
    ["x = x--", (x) => { x = x--; return x; }, 1, 1],
    ["x = x++ with a BigInt", (x) => { x = x++; return x; }, 1n, 1n],
    ["x = x++ with a string", (x) => { x = x++; return x; }, "5", 5],
    ["x = x-- with an object", (x) => { x = x--; return x; }, { valueOf: () => 7 }, 7],
    ["x = x ? x++ : 0", (x) => { x = x ? x++ : 0; return x; }, 3, 3],
    ["x = (0, x++)", (x) => { x = (0, x++); return x; }, 3, 3],
    ["y = x = x++", (x) => { let y; y = x = x++; return [y, x]; }, 3, [3, 3]],
    ["x = x > 0 && x--", (x) => { x = x > 0 && x--; return x; }, 3, 3],
  ])("%s stores the old value", (_, run, start, expected) => {
    expect(run(start)).toEqual(expected);
  });

  test("undefined becomes NaN", () => {
    let x;
    x = x++;
    expect(x).toBe(NaN);
  });

  test("x = (x++, x++) stores the value between the updates", () => {
    let x = 3;
    x = (x++, x++);
    expect(x).toBe(4);
  });

  test("x = (x = x++) + 1 adds to the old value", () => {
    let x = 3;
    x = (x = x++) + 1;
    expect(x).toBe(4);
  });

  test("a Symbol throws a TypeError and stays the variable's value", () => {
    const symbol = Symbol("s");
    const run = (x) => { try { x = x++; } catch (error) { return [error.name, x]; } };
    expect(run(symbol)).toEqual(["TypeError", symbol]);
  });

  test.each([
    ["x = x++ || x", (x) => { x = x++ || x; return x; }, 0, 1],
    ["x = x++ ? x : 9", (x) => { x = x++ ? x : 9; return x; }, -1, 0],
    ["x = x++ + x", (x) => { x = x++ + x; return x; }, 3, 7],
    ["x = [x++, x][1]", (x) => { x = [x++, x][1]; return x; }, 3, 4],
  ])("%s reads the new value after the update", (_, run, start, expected) => {
    expect(run(start)).toBe(expected);
  });

  test.each([
    ["x = x++ || fail()", (x) => { try { x = x++ || fail(); } catch {} return x; }, 0, 1],
    ["x = x++ && fail()", (x) => { try { x = x++ && fail(); } catch {} return x; }, 1, 2],
    ["x = (x++, fail())", (x) => { try { x = (x++, fail()); } catch {} return x; }, 1, 2],
  ])("%s keeps the update when the rest of the value throws", (_, run, start, expected) => {
    expect(run(start)).toBe(expected);
  });

  test("a variable a closure captures gets the old value", () => {
    let x = 1;
    const read = () => x;
    x = x++;
    expect([x, read()]).toEqual([1, 1]);
  });

  test("a loop that runs often never changes the variable", () => {
    let x = 1, sum = 0;
    for (const _ of Array.from({ length: 3000 })) { x = x++; sum += x; }
    expect([x, sum]).toEqual([1, 3000]);
  });
});
