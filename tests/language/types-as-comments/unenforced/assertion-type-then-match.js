/*---
description: An is after the complete type of an as or satisfies assertion starts a match, outside a function type's return type, where it belongs to a type predicate
features: [types-as-comments, pattern-matching]
---*/

// `v as number is 5` is TypeScript's error; here `is` matches the asserted
// value. In a function type's return type a name and `is` start a predicate
// instead (assertion-return-type-predicates.ts).

describe("is after a complete type still starts a match", () => {
  test("after a type that is no return type", () => {
    const v = 5;

    expect(v as number is 5).toBe(true);
    expect(v as unknown is 6).toBe(false);
    expect(v satisfies number is 5).toBe(true);
    expect(v as ((x: unknown) => unknown) is 5).toBe(true);
    expect(v as Array<(x: unknown) => unknown> is 5).toBe(true);
  });

  test("after a function type whose return type is complete", () => {
    const v = 5;

    expect(v as (x: unknown) => typeof x is 5).toBe(true);
    expect(v as (x: unknown) => string[] is 5).toBe(true);
  });
});
