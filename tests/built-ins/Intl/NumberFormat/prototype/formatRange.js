/*---
description: Intl.NumberFormat.prototype.formatRange
features: [Intl]
---*/

const isIntl = typeof Intl !== "undefined";
const hasFullICU = isIntl && new Intl.NumberFormat("en-US").format(NaN) === "NaN";
// without ICU a number has no locale's format
const hasLocaleFormats = isIntl && new Intl.NumberFormat("en-US").format(1234) === "1,234";

describe.runIf(isIntl)("Intl.NumberFormat.prototype.formatRange", () => {
  test("formatRange is exposed", () => {
    const nf = new Intl.NumberFormat("en-US");
    expect(typeof nf.formatRange).toBe("function");
  });

  test("formats a currency range with locale range separator", () => {
    const nf = new Intl.NumberFormat("en-US", {
      style: "currency",
      currency: "USD",
      maximumFractionDigits: 0
    });
    expect(nf.formatRange(3, 5)).toBe("$3 – $5");
  });

  test("formats pt-PT currency ranges with the locale currency pattern", () => {
    const nf = new Intl.NumberFormat("pt-PT", {
      style: "currency",
      currency: "EUR",
      maximumFractionDigits: 0
    });

    if (!hasFullICU) {
      expect(typeof nf.formatRange(3, 5)).toBe("string");
      return;
    }

    expect(nf.resolvedOptions().locale).toBe("pt-PT");
    expect(nf.formatRange(3, 5)).toBe("3 - 5\u00a0\u20ac");
  });

  test("uses approximate formatting for values equal after rounding", () => {
    const nf = new Intl.NumberFormat("en-US", {
      style: "currency",
      currency: "USD",
      maximumFractionDigits: 0
    });
    expect(nf.formatRange(2.9, 3.1)).toBe("~$3");
  });

  // ICU 74 wrote 100 times the percentage when both ends gave the same text (#4131)
  for (const [name, start, end, text] of [
    ["two equal numbers", 3, 3, "~300%"],
    ["two numbers that round to the same text", 0.031, 0.034, "~3%"],
    ["two equal BigInts", 3n, 3n, "~300%"],
    ["two equal decimal strings with an exponent", "1.25e1", "12.5", "~1,250%"],
    ["an equal string and BigInt beyond a number's precision", "12345678901234567", 12345678901234567n,
      "~1,234,567,890,123,456,700%"],
    ["two infinities", Infinity, Infinity, "~\u221E%"],
    ["two negative zeros", -0, -0, "~-0%"],
    ["two different numbers", 0.07, 0.29, "7% – 29%"],
  ]) {
    test.runIf(hasLocaleFormats)(`formatRange with style percent: ${name}`, () => {
      expect(new Intl.NumberFormat("en", { style: "percent" }).formatRange(start, end)).toBe(text);
    });
  }

  test("preserves ICU default fraction precision", () => {
    const nf = new Intl.NumberFormat("en-US");
    expect(nf.formatRange(1.2, 1.8)).toBe("1.2–1.8");
  });

  test("applies roundingIncrement before range formatting", () => {
    const nf = new Intl.NumberFormat("en-US", {
      minimumFractionDigits: 2,
      maximumFractionDigits: 2,
      roundingIncrement: 5
    });
    if (!hasFullICU) {
      expect(typeof nf.formatRange(1.21, 1.22)).toBe("string");
      return;
    }
    expect(nf.formatRange(1.21, 1.22)).toBe("~1.20");
  });

  test("uses endpoint formatting for mixed rounding priority", () => {
    const nf = new Intl.NumberFormat("en-US", {
      useGrouping: false,
      roundingPriority: "morePrecision",
      minimumFractionDigits: 1,
      maximumFractionDigits: 3,
      minimumSignificantDigits: 3,
      maximumSignificantDigits: 3,
    });
    expect(nf.formatRange(1, 1.23456)).toBe("1.0–1.235");
  });

  test("throws RangeError for NaN endpoints", () => {
    const nf = new Intl.NumberFormat("en-US");
    expect(() => nf.formatRange(NaN, 1)).toThrow(RangeError);
    expect(() => nf.formatRange(1, NaN)).toThrow(RangeError);
  });

  test("formatRange keeps the sign of a negative zero next to a BigInt", () => {
    const nf = new Intl.NumberFormat("en-US");
    expect(nf.formatRange(-0, 10n)).toBe(nf.formatRange(-0, 10));
    expect(nf.formatRange("-1e-400", 10n)).toBe(nf.formatRange(-0, 10));
  });

  test.runIf(hasFullICU)("formatRange strips the trailing zeros of each whole end with trailingZeroDisplay stripIfInteger", () => {
    const nf = new Intl.NumberFormat("en", { minimumFractionDigits: 2, trailingZeroDisplay: "stripIfInteger" });
    expect(nf.formatRange(1, 2)).toBe("1–2");
    expect(nf.formatRange(1, 2.5)).toBe("1–2.50");
  });

  test.runIf(hasLocaleFormats)("formatRange writes brackets around a negative accounting amount in English", () => {
    const nf = new Intl.NumberFormat("en-US", { style: "currency", currency: "USD", currencySign: "accounting" });
    expect(nf.formatRange(-3, 5)).toBe("($3.00) – $5.00");
  });

  test.runIf(hasLocaleFormats)("formatRange writes no brackets around a negative accounting amount in German", () => {
    const nf = new Intl.NumberFormat("de", { style: "currency", currency: "USD", currencySign: "accounting" });
    expect(nf.formatRange(-3, 5)).toBe("-3,00\u00A0$ – 5,00\u00A0$");
  });

  test.runIf(!hasLocaleFormats)("formatRange without ICU gives plain numbers for accounting amounts", () => {
    const nf = new Intl.NumberFormat("en-US", { style: "currency", currency: "USD", currencySign: "accounting" });
    expect(nf.formatRange(-3, 5)).toBe("-3–5");
  });
});
