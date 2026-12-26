/*---
description: >
  In a TypeScript body that warning mode skips, a class expression's type
  parameters, and the type arguments in its `extends` and `implements`
  clauses, braces included, come before its body, whose `}` ends an operand:
  a `/` after it divides. The code after the body runs.
features: [parser-warnings, unsupported-features, types-as-comments]
---*/

const hasGoccia = typeof Goccia !== "undefined";

describe.runIf(hasGoccia)("a skipped TypeScript body reads a class expression as an operand", () => {
  test("type parameters and type arguments before the body", () => {
    function f(B: any): number {
      const a = class A<T extends { k: number }> extends B<{ k: T }> implements I<{}> {} / 2;
      const b = class<T> extends B<Map<string, Array<{ v: T }>>> { m(): { k: number } { return { k: 1 / 2 }; } } / 2;
      const c = class implements I<{ a: 1 }>, J {} / 2;
      return a + b + c;
    }
    const after: number = 4 / 2;
    expect(after).toBe(2);
  });
});
