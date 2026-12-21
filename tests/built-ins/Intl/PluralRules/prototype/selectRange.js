/*---
description: Intl.PluralRules.prototype.selectRange
features: [Intl]
---*/

const isIntl = typeof Intl !== "undefined";

describe.runIf(isIntl)("Intl.PluralRules.prototype.selectRange", () => {
  test("selectRange accepts BigInt and mixed Number and BigInt arguments", () => {
    const pr = new Intl.PluralRules("en");
    expect(pr.selectRange(1n, 2n)).toBe(pr.selectRange(1, 2));
    expect(pr.selectRange(0, 1n)).toBe(pr.selectRange(0, 1));
    expect(pr.selectRange(2n, 1)).toBe(pr.selectRange(2, 1));
  });

  test("selectRange accepts decimal strings", () => {
    const pr = new Intl.PluralRules("en");
    expect(pr.selectRange("1", "1")).toBe(pr.selectRange(1, 1));
  });

  test("selectRange throws a TypeError for a missing end", () => {
    expect(() => new Intl.PluralRules("en").selectRange(1n)).toThrow(TypeError);
  });

  test("selectRange throws a RangeError for NaN after converting both ends", () => {
    const pr = new Intl.PluralRules("en");
    expect(() => pr.selectRange(1n, NaN)).toThrow(RangeError);
    expect(() => pr.selectRange("abc", 1n)).toThrow(RangeError);
  });
});
