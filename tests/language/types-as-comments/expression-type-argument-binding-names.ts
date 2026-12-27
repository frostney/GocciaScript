/*---
description: The type arguments of a call, of new and of a value take the binding names an annotation takes, contextual words, non-ASCII and escaped names and an escaped this parameter among them
features: [types-as-comments]
---*/

// A list that holds `debugger` or another escaped reserved word as a name is
// no list, as in an annotation (scripts/test-cli-parser.ts).

const id = <F,>(f: F): F => f;

describe("binding names in an expression's type arguments", () => {
  test("a call's, new's and a value's function types", () => {
    const a = id<(as: number, from: string, größe: boolean) => void>(1);
    const b = id<(\u0074his: Window, \u0078: number) => void>(2);
    const c = new Map<string, <\u0054>(of: T) => T>();
    const d = id<<Ä>(let: Ä) => Ä>;

    expect([a, b, c.size, d(3)]).toEqual([1, 2, 0, 3]);
  });
});
