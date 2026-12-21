/*---
description: >
  RegExp v flag with i: every class set operand is simple-case-folded before
  union, intersection, subtraction and complement (ES2026 §22.2.2.9.5
  MaybeSimpleCaseFolding, §22.2.2.9.6 CharacterComplement)
features: [RegExp, UnicodeSets]
---*/

// U+212A KELVIN SIGN folds to k; U+017F LATIN SMALL LETTER LONG S folds to s.

describe("\\q{} operands are folded", () => {
  test("a folded single code point is removed by subtraction", () => {
    expect(/[\p{Any}--\q{\u212A}]/iv.test("k")).toBe(false);
    expect(/[\p{Any}--\q{\u212A}]/iv.test("K")).toBe(false);
    expect(/[\p{Any}--\q{\u212A}]/iv.test("\u212A")).toBe(false);
    expect(/[\p{Any}--\q{\u212A}]/iv.test("j")).toBe(true);
  });

  test("a folded single code point intersects ASCII", () => {
    expect(/[\p{ASCII}&&\q{\u212A}]/iv.test("k")).toBe(true);
    expect(/[\p{ASCII}&&\q{\u212A}]/iv.test("\u212A")).toBe(true);
    expect(/[\p{ASCII}&&\q{\u212A}]/iv.test("j")).toBe(false);
  });

  test("folded strings compare equal in subtraction and intersection", () => {
    expect(/^[\q{sk}--\q{\u017F\u212A}]$/iv.test("sk")).toBe(false);
    expect(/^[\q{SK}&&\q{\u017F\u212A}]$/iv.test("sk")).toBe(true);
    expect(/^[\q{SK}&&\q{\u017F\u212A}]$/iv.test("\u017FK")).toBe(true);
  });

  test("without i the strings stay distinct", () => {
    expect(/^[\q{sk}--\q{\u017F\u212A}]$/v.test("sk")).toBe(true);
    expect(/[\p{Any}--\q{\u212A}]/v.test("k")).toBe(true);
  });
});

describe("property operands are folded", () => {
  test("subtracting ASCII removes characters that fold into it", () => {
    expect(/[\p{Any}--\p{ASCII}]/iv.test("\u017F")).toBe(false);
    expect(/[\p{Any}--\p{ASCII}]/iv.test("\u212A")).toBe(false);
    expect(/[\p{Any}--\p{ASCII}]/iv.test("\u00E9")).toBe(true);
  });

  test("an uppercase category intersects a lowercase letter", () => {
    expect(/[\p{gc=Lu}&&a]/iv.test("a")).toBe(true);
    expect(/[\p{gc=Lu}&&a]/iv.test("A")).toBe(true);
    // ecma262 issue #4006: the lone General_Category form folds the same way.
    expect(/[\p{Lu}&&a]/iv.test("a")).toBe(true);
    expect(/[\p{Lu}&&a]/v.test("a")).toBe(false);
  });

  test("\\P{} is the complement of the folded property", () => {
    expect(/\P{ASCII}/iv.test("\u017F")).toBe(false);
    expect(/\P{ASCII}/iv.test("\u212A")).toBe(false);
    expect(/\P{ASCII}/iv.test("S")).toBe(false);
    expect(/\P{ASCII}/iv.test("\u00E9")).toBe(true);
    expect(/\P{ASCII}/iv.test("\u00C9")).toBe(true);
    expect(/[\P{ASCII}]/iv.test("\u017F")).toBe(false);
    expect(/[\P{ASCII}&&\p{L}]/iv.test("\u212A")).toBe(false);
    expect(/[\P{ASCII}&&\p{L}]/iv.test("\u00C9")).toBe(true);
    expect(new RegExp("\\P{Lowercase_Letter}", "iv").test("a")).toBe(false);
    expect(new RegExp("\\P{Lowercase_Letter}", "iv").test("A")).toBe(false);
    expect(new RegExp("\\P{Lowercase_Letter}", "iv").test("1")).toBe(true);
  });

  test("with u instead of v, \\P{} keeps its unfolded complement", () => {
    expect(/\P{ASCII}/iu.test("\u017F")).toBe(true);
    expect(/\P{ASCII}/iu.test("s")).toBe(true);
    expect(/\P{ASCII}/iu.test("a")).toBe(false);
  });
});

describe("complements are taken within folded characters", () => {
  test("a nested class keeps its folded members", () => {
    expect(/[[[\p{Lu}]]&&a]/iv.test("a")).toBe(true);
    expect(/[[[\q{\u212A}]]--k]/iv.test("\u212A")).toBe(false);
  });

  test("a nested negated class excludes characters that fold out of it", () => {
    expect(/[[^\p{ASCII}]&&\p{L}]/iv.test("\u017F")).toBe(false);
    expect(/[[^\p{ASCII}]&&\p{L}]/iv.test("\u00E9")).toBe(true);
  });

  test("\\D minus a letter removes both cases of it", () => {
    expect(/[\D--a]/iv.test("A")).toBe(false);
    expect(/[\D--a]/iv.test("a")).toBe(false);
    expect(/[\D--a]/iv.test("b")).toBe(true);
    expect(/[\D--a]/v.test("A")).toBe(true);
  });

  test("\\W minus a letter still excludes characters that fold to word characters", () => {
    expect(/[\W--z]/iv.test("\u017F")).toBe(false);
    expect(/[\W--z]/iv.test("!")).toBe(true);
  });
});

describe("folding follows the i modifier", () => {
  test("(?i:) folds the operands of a class inside it", () => {
    expect(/(?i:[\p{Any}--\q{\u212A}])/v.test("k")).toBe(false);
    expect(/(?-i:[\p{Any}--\q{\u212A}])/iv.test("k")).toBe(true);
  });
});

describe("large classes", () => {
  // More than 128 strings compile to one string-set instruction, which
  // folds the input before comparing it with the folded strings.
  test("a class of more than 128 strings matches either case", () => {
    const strings = Array.from({ length: 129 }, (_, i) => "A" + i).join("|");
    const re = new RegExp("^[\\q{" + strings + "}]$", "iv");
    expect(re.test("A5")).toBe(true);
    expect(re.test("a5")).toBe(true);
    expect(re.test("a128")).toBe(true);
    expect(re.test("b5")).toBe(false);
    const longS = Array.from({ length: 129 }, (_, i) => "\u017F" + i).join("|");
    expect(new RegExp("^[\\q{" + longS + "}]$", "iv").test("S7")).toBe(true);
  });

  test("a property of strings outside a class matches either case", () => {
    // U+24C2 CIRCLED LATIN CAPITAL LETTER M folds to U+24DC.
    expect(/^\p{RGI_Emoji}$/iv.test("\u24C2\uFE0F")).toBe(true);
    expect(/^\p{RGI_Emoji}$/iv.test("\u24DC\uFE0F")).toBe(true);
    expect(/^[\p{RGI_Emoji}]$/iv.test("\u24DC\uFE0F")).toBe(true);
    expect(/^\p{RGI_Emoji}$/v.test("\u24DC\uFE0F")).toBe(false);
  });

  test("a long run of one repeated letter compiles", () => {
    const re = new RegExp("[" + "a".repeat(1025) + "]", "iv");
    expect(re.test("A")).toBe(true);
    expect(re.test("b")).toBe(false);
  });

  test("a nested class or \\P{} after a long run of letters still counts", () => {
    const run = "a".repeat(1024);
    expect(new RegExp("[" + run + "[b]]", "iv").test("b")).toBe(true);
    expect(new RegExp("[" + run + "\\P{ASCII}]", "iv").test("\u00E9")).toBe(true);
    expect(new RegExp("[" + run + "\\P{ASCII}]", "iv").test("b")).toBe(false);
  });

  test("a union of large properties keeps the members of each", () => {
    const re = new RegExp("[\\p{Cn}\\p{L}\\p{Mn}\\p{Po}\\p{So}]", "iv");
    expect(re.test("\u{1F600}")).toBe(true);
    expect(re.test("\u2603")).toBe(true);
    expect(re.test("\u00C9")).toBe(true);
    expect(re.test("5")).toBe(false);
  });
});
