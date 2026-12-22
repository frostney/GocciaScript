/*---
description: The name of an interface or a type alias may be any word that is not reserved, with or without an escape
features: [types-as-comments]
---*/

// An interface's or a type alias's name binds nothing at run time, so it is
// checked as an ambient declaration's name is: `debugger` and a reserved word
// written with an escape are refused (scripts/test-cli-parser.ts), and these
// words are names.
describe("words that name an interface or a type alias", () => {
  test("an escape that spells no reserved word names an interface", () => {
    interface \u0044 { a: number }
    const value: D = { a: 1 };
    expect(value.a).toBe(1);
  });

  test("a braced escape that spells no reserved word names a type alias", () => {
    type \u{45} = number;
    const value: E = 2;
    expect(value).toBe(2);
  });

  test("words only strict code reserves name a type alias and an interface", () => {
    type let = number;
    type static = string;
    interface implements { a: number }
    const value: implements = { a: 3 };
    expect(value.a).toBe(3);
  });

  test("words that are keywords only in some places name a type alias and an interface", () => {
    type type = number;
    type declare = string;
    interface of { a: number }
    interface async { b: number }
    const value: of = { a: 4 };
    expect(value.a).toBe(4);
  });
});
