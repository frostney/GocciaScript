/*---
description: Intl.PluralRules.prototype.selectRange
features: [Intl]
---*/

const isIntl = typeof Intl !== "undefined";

describe.runIf(isIntl)("Intl.PluralRules.prototype.selectRange", () => {
  test("selectRange accepts BigInt and mixed Number and BigInt arguments", () => {
    const pr = new Intl.PluralRules("en");
    expect(pr.selectRange(1n, 2n)).toBe("other");
    expect(pr.selectRange(0, 1n)).toBe("one");
    expect(pr.selectRange(2n, 1)).toBe("one");
    // the end's exact digits: 10 ** 20 + 2 as a Number is 10 ** 20, which Polish puts in "many"
    expect(new Intl.PluralRules("pl").selectRange(0, 10n ** 20n + 2n)).toBe("few");
  });

  test("selectRange accepts decimal strings at their own precision", () => {
    const ceil = new Intl.PluralRules("en", { roundingMode: "ceil", maximumFractionDigits: 0 });
    expect(ceil.selectRange("1", "1")).toBe("one");
    expect(ceil.selectRange("0", "1.0000000000000001")).toBe("other");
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
