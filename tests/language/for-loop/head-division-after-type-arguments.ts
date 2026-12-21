/*---
description: With traditional loops enabled a for(init; test; update) head keeps its reading when a division follows the > that closes a type argument list, which the scan for the head's own semicolon takes for the start of a regular expression that ends at the update's division (ES2026 §14.7.4)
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
