/*---
description: A function type's return type after as or satisfies takes a type predicate as an annotation's does, so its is belongs to the type; an is after a complete type still starts a match
features: [types-as-comments, pattern-matching]
---*/

// TypeScript 5.9.3 reads a function type's return type with
// parseTypeOrTypePredicate wherever the function type stands, so after `=>`
// a name and `is` start a predicate: `v as (x: unknown) => unknown is 5` is
// `v` asserted to the type `(x: unknown) => unknown is 5`, and the program
// gives `v`. Before this reading GocciaScript ended the type at `is` and
// matched `v` against 5. Outside a return type `is` after a type still starts
// a match (assertion-type-then-match.js).

describe("a predicate in a function type's return type after as or satisfies", () => {
  test("the predicate is part of the type, so the value is the result", () => {
    const v = 5;

    expect(v as (x: unknown) => unknown is 5).toBe(5);
    expect(v as (x: unknown) => x is number).toBe(5);
    expect(v as (this: unknown) => this is number).toBe(5);
    expect(v as (x: unknown) => asserts x is number).toBe(5);
    expect(v as new (x: unknown) => x is number).toBe(5);
    expect(v as <T>(x: T) => x is T & {}).toBe(5);
    expect(v as (a: unknown) => (b: unknown) => b is 5).toBe(5);
    expect(v satisfies unknown as (x: unknown) => x is 5).toBe(5);
  });

  test("a name that is also a keyword of type syntax is the predicate's target", () => {
    const v = 6;

    expect(v as (keyof: unknown) => keyof is string).toBe(6);
    expect(v as (asserts: unknown) => asserts is string).toBe(6);
    expect(v as (readonly: unknown) => readonly is string).toBe(6);
  });

  test("a target whose name is not ASCII or is escaped", () => {
    const v = 8;

    expect(v as (größe: unknown) => größe is number).toBe(8);
    expect(v as (\u0078: unknown) => \u0078 is number).toBe(8);
    expect(v as (x: unknown) => asserts \u0078 is number).toBe(8);
  });

  test("the expression goes on after the predicate's type", () => {
    const v = 7;
    const r = (v as (x: unknown) => x is number) + 1;

    expect(r).toBe(8);
    expect((v as (x: unknown) => x is 7 | 8) === 7).toBe(true);
  });
});
