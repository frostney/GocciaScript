/*---
description: Intl.PluralRules.prototype.select
features: [Intl]
---*/

const isIntl = typeof Intl !== "undefined";

describe.runIf(isIntl)("Intl.PluralRules.prototype.select", () => {
  test("select(0) returns 'other' for English", () => {
    const pr = new Intl.PluralRules("en");
    expect(pr.select(0)).toBe("other");
  });

  test("select(1) returns 'one' for English", () => {
    const pr = new Intl.PluralRules("en");
    expect(pr.select(1)).toBe("one");
  });

  test("select(2) returns 'other' for English", () => {
    const pr = new Intl.PluralRules("en");
    expect(pr.select(2)).toBe("other");
  });

  test("select returns a string", () => {
    const pr = new Intl.PluralRules("en");
    expect(typeof pr.select(5)).toBe("string");
  });

  test("select accepts BigInt values and selects on their exact digits", () => {
    expect(new Intl.PluralRules("en").select(1n)).toBe("one");
    expect(new Intl.PluralRules("fr").select(1000000n)).toBe("many");
    expect(new Intl.PluralRules("pl").select(2n)).toBe("few");
    expect(new Intl.PluralRules("pl").select(5n)).toBe("many");
    // 10 ** 20 + 2 as a Number is 10 ** 20, which Polish puts in "many"
    expect(new Intl.PluralRules("pl").select(10n ** 20n + 2n)).toBe("few");
    expect(new Intl.PluralRules("pl").select("100000000000000000002")).toBe("few");
    expect(new Intl.PluralRules("en", { type: "ordinal" }).select(2n)).toBe("two");
    expect(new Intl.PluralRules("en", { type: "ordinal" }).select(12n)).toBe("other");
  });

  test("select rounds a decimal string at its own precision", () => {
    const ceil = new Intl.PluralRules("en", { roundingMode: "ceil", maximumFractionDigits: 0 });
    expect(ceil.select(1.0000000000000001)).toBe("one");
    expect(ceil.select("1.0000000000000001")).toBe("other");
    const floor = new Intl.PluralRules("en", { roundingMode: "floor", maximumFractionDigits: 0 });
    expect(floor.select(0.99999999999999999)).toBe("one");
    expect(floor.select("0.99999999999999999")).toBe("other");
  });

  test("select applies the rounding mode to Numbers", () => {
    expect(new Intl.PluralRules("en", { roundingMode: "ceil", maximumFractionDigits: 0 }).select(1.2)).toBe("other");
    expect(new Intl.PluralRules("en", { roundingMode: "floor", maximumFractionDigits: 0 }).select(1.8)).toBe("one");
    expect(new Intl.PluralRules("en", { maximumSignificantDigits: 1 }).select(1.4)).toBe("one");
  });

  test("select sees visible fraction digits and the compact exponent", () => {
    expect(new Intl.PluralRules("en", { minimumFractionDigits: 1 }).select(1)).toBe("other");
    // "1,5 M": the compact exponent 6 makes it "many", where plain 1 500 000 is "other"
    expect(new Intl.PluralRules("fr").select(1.5e6)).toBe("other");
    expect(new Intl.PluralRules("fr", { notation: "compact" }).select(1.5e6)).toBe("many");
    expect(new Intl.PluralRules("fr", { notation: "compact" }).select("1500000")).toBe("many");
    expect(new Intl.PluralRules("en", { type: "ordinal" }).select("3")).toBe("few");
  });

  test("select returns 'other' for NaN and the infinities", () => {
    const pr = new Intl.PluralRules("en");
    expect(pr.select(NaN)).toBe("other");
    expect(pr.select("abc")).toBe("other");
    expect(pr.select("Infinity")).toBe("other");
    expect(pr.select("-Infinity")).toBe("other");
    expect(pr.select("1e400")).toBe("other");
    expect(pr.select("0x1")).toBe("one");
  });

  // ECMA-402 17.5.2 ResolvePlural selects on the string FormatNumericToString gives
  test("select sees no fraction digits on a whole number with trailingZeroDisplay stripIfInteger", () => {
    const strip = new Intl.PluralRules("en", { minimumFractionDigits: 2, trailingZeroDisplay: "stripIfInteger" });
    expect(strip.select(1)).toBe("one");
    expect(strip.select(1.5)).toBe("other");
    expect(new Intl.PluralRules("en", { minimumFractionDigits: 2 }).select(1)).toBe("other");
    expect(new Intl.PluralRules("en", {
      minimumFractionDigits: 2, maximumFractionDigits: 2, trailingZeroDisplay: "stripIfInteger",
    }).select(1.001)).toBe("one");
  });
});
