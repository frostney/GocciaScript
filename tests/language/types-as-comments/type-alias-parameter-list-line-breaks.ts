/*---
description: Without ASI a type alias reads its type parameter list across line breaks, from a < after its name on the same line or the next one
features: [types-as-comments]
---*/

// `export` and `declare` are only valid at module scope, so those forms are
// declared here rather than inside their tests.
export type ExportedDefault<A
= number> = A;
export type ExportedListOnNextLine
<A> = A;
declare type DeclaredClosingGreaterEqual<A = Array<number>
>= A;
export declare type ExportedDeclaredConstrainedDefault<A extends string
= "x"> = A;

const afterModuleScopeAliases = 1;

describe("a type alias whose type parameter list goes on across a line break without ASI", () => {
  test("a default's = on the next line", () => {
    let ran = 0;
    type T<A
    = number> = A;
    ran = 1;

    expect(ran).toBe(1);
  });

  test("a default's = on the next line after a constraint", () => {
    let ran = 0;
    type T<A extends string
    = "x"> = A;
    ran = 1;

    expect(ran).toBe(1);
  });

  test("a >= that closes the list on the next line", () => {
    let ran = 0;
    type T<A = Array<number>
    >= A;
    ran = 1;

    expect(ran).toBe(1);
  });

  test("the list's < on the line after the name", () => {
    let ran = 0;
    type T
    <A> = A;
    ran = 1;

    expect(ran).toBe(1);
  });

  test("the exported and declared forms", () => {
    expect(afterModuleScopeAliases).toBe(1);
  });
});
