/*---
description: >
  Warning mode reads a statement of a kind that is off as the parser reads it
  with the options of the kinds it skips on: in TypeScript a type, an `as` or
  `satisfies` assertion and a non-null `!` are read where they stand, so a `/`
  after one divides, in a loop's head and in its body.
features: [parser-warnings, unsupported-features]
---*/

const hasGoccia = typeof Goccia !== "undefined";

describe.runIf(hasGoccia)("a skipped statement's types are read as the parser reads them", () => {
  test("a division after a type in a skipped loop", () => {
    const a: any = 8;
    const seen: number[] = [];
    for (let j = a as Array<number> / 2; j < 5; j++) { seen.push(j); }
    for (let j = a satisfies Array<number> / 2; j < 5; j++) { seen.push(j); }
    for (let j = 0; j < 1; j++) { const y = a as Array<number> / 2; seen.push(y); }
    for (let j = 0; j < 1; j++) { const y = a! / 2; seen.push(y); }
    for (const x in [a as Array<number> / 2]) { seen.push(1); }
    for (const x in {}) { const y = a as Array<number> / 2; seen.push(y); }
    expect(seen).toEqual([]);
  });

  test("types in a skipped function and var", () => {
    function f<T>(x: T, y: Map<string, number> = new Map()): Array<T> { return [x as T] / 2; }
    var g = <T,>(x: T): T => x! / 2;
    var h: Array<number> = [1] as Array<number>;
    const after = 4 / 2;
    expect(after).toBe(2);
  });
});
