/*---
description: The type arguments of a call, of new and of a value take the binding names an annotation takes, contextual words, non-ASCII and escaped names and an escaped this parameter among them
features: [types-as-comments]
---*/

// A list that holds `debugger` or another escaped reserved word as a name is
// no list, as in an annotation, and so is a tuple label that is a reserved
// word starting no type, `[debugger: T]` (scripts/test-cli-parser.ts).

const id = <F,>(f: F): F => f;

describe("binding names in an expression's type arguments", () => {
  test("a call's, new's and a value's function types", () => {
    const a = id<(as: number, from: string, größe: boolean) => void>(1);
    const b = id<(\u0074his: Window, \u0078: number) => void>(2);
    const c = new Map<string, <\u0054>(of: T) => T>();
    const d = id<<Ä>(let: Ä) => Ä>;

    expect([a, b, c.size, d(3)]).toEqual([1, 2, 0, 3]);
  });

  test("a tuple element's label: a name, a word that starts a type, or any word after ...", () => {
    const a = id<[string: 1, größe?: 2, \u0061s: 3]>(1);
    const b = id<[true: 1, \u0074rue: 2, \u0076oid: 3]>(2);
    const c = new Map<string, [...debugger: 1[]]>();
    const d = id<[...\u0062reak?: 1[]]>(4);

    expect([a, b, c.size, d]).toEqual([1, 2, 0, 4]);
  });

  test("a mapped type's key after + or - is any word, however written", () => {
    const a = id<{ -readonly [debugger in "a"]: 1 }>(1);
    const b = new Map<string, { +readonly [\u0062reak in "a"]: 1 }>();
    const c = id<{ -readonly [break in "a"]-?: 1 }>;
    const d = id<{ +readonly [größe in "a"]: 1 }>(4);

    expect([a, b.size, c(3), d]).toEqual([1, 0, 3, 4]);
  });
});
