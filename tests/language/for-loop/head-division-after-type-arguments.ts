/*---
description: A for(init; test; update) loop runs when its head divides directly after the > that closes a type argument list, in each part of the head and with a second division in its update, and a for-of loop over such a division stays a for-of loop (ES2026 §14.7.4, §14.7.5). Every test is a guard: these loops ran before a for head with no semicolon of its own became a SyntaxError (#3067), and the file holds in place that such a division gets no loop refused under that rule
features: [compat-traditional-for-loop, types-as-comments]
---*/

describe("a for head holding a division after a type argument list", () => {
  test("a let initializer that divides a cast", () => {
    const a: unknown = 8;
    let seen = 0;
    for (let x = a as Readonly<number> / 2, i = 0; i < 1; i += 2 / 2) seen = x;
    expect(seen).toBe(4);
  });

  test("an initializer that assigns a divided cast", () => {
    const a: unknown = 8;
    let x = 0;
    let i = 0;
    for (x = a as Readonly<number> / 2, i = 0; i < 1; i += 2 / 2) {}
    expect(x).toBe(4);
    expect(i).toBe(1);
  });

  test("a test that divides a cast", () => {
    const a: unknown = 8;
    let seen = 0;
    for (let x = 0, i = 0; x = a as Readonly<number> / 2, i < 1; i += 2 / 2) seen = x;
    expect(seen).toBe(4);
  });

  test("an update that divides a cast", () => {
    const a: unknown = 8;
    const seen: number[] = [];
    for (let x = 0, i = 0; i < 2; x = a as Readonly<number> / 2, i += 2 / 2) seen.push(x);
    expect(seen).toEqual([0, 4]);
  });

  test("a for-of loop over a divided cast is no for(init; test; update) loop", () => {
    const a: unknown = 8;
    const seen: number[] = [];
    for (const x of [a as Readonly<number> / 2, 2 / 2]) seen.push(x);
    expect(seen).toEqual([4, 1]);
  });
});
