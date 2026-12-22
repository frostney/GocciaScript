/*---
description: The name of an interface, a type alias, a namespace or a module may be any word that is not reserved, with or without an escape
features: [types-as-comments]
---*/

// An interface's, a type alias's, a namespace's or a module's name binds
// nothing at run time, so it is checked as an ambient declaration's name is:
// `debugger` and a reserved word written with an escape are refused
// (scripts/test-cli-parser.ts), and these words are names. A namespace or a
// module is declared at the top level, where TypeScript takes it.
declare namespace async {}
const afterNamespaceNamedAsync = 1;
declare module type {}
const afterModuleNamedType = 2;
declare namespace \u0044 {}
const afterNamespaceNamedWithAnEscape = 3;
declare namespace Shapes.debugger {}
const afterDottedNamespaceEndingInDebugger = 4;
declare namespace Shapes.class.Solids {}
const afterDottedNamespaceWithAKeywordInside = 5;
declare module "shapes" {}
const afterModuleNamedByAString = 6;

describe("words that name a namespace or a module", () => {
  test("a contextual word names a namespace and a module", () => {
    expect(afterNamespaceNamedAsync + afterModuleNamedType).toBe(3);
  });

  test("an escape that spells no reserved word names a namespace", () => {
    expect(afterNamespaceNamedWithAnEscape).toBe(3);
  });

  test("a part after a dot may be a reserved word", () => {
    expect(afterDottedNamespaceEndingInDebugger + afterDottedNamespaceWithAKeywordInside).toBe(9);
  });

  test("a module may be named by a string", () => {
    expect(afterModuleNamedByAString).toBe(6);
  });
});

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
    type yield = boolean;
    interface implements { a: number }
    const value: implements = { a: 3 };
    expect(value.a).toBe(3);
  });

  test("words that are keywords only in some places name a type alias and an interface", () => {
    type type = number;
    type await = string;
    type declare = string;
    interface of { a: number }
    interface async { b: number }
    const value: of = { a: 4 };
    expect(value.a).toBe(4);
  });
});
