/*---
description: Intl.NumberFormat.prototype.formatToParts
features: [Intl]
---*/

const isIntl = typeof Intl !== "undefined";
const hasFullICU = isIntl && new Intl.NumberFormat("en-US").format(NaN) === "NaN";
// without ICU a number has no locale's format
const hasLocaleFormats = isIntl && new Intl.NumberFormat("en-US").format(1234) === "1,234";

const partsString = (parts) => {
  return parts.map((part) => part.value).join("");
};

describe.runIf(isIntl)("Intl.NumberFormat.prototype.formatToParts", () => {
  test("formatToParts converts omitted and undefined values to NaN", () => {
    const nf = new Intl.NumberFormat("en-US");
    if (!hasFullICU) {
      expect(typeof partsString(nf.formatToParts())).toBe("string");
      expect(typeof partsString(nf.formatToParts(undefined))).toBe("string");
      return;
    }
    expect(partsString(nf.formatToParts())).toBe("NaN");
    expect(partsString(nf.formatToParts(undefined))).toBe("NaN");
  });

  test.runIf(hasFullICU)("formatToParts leaves out the decimal and fraction of a whole number with trailingZeroDisplay stripIfInteger", () => {
    const nf = new Intl.NumberFormat("en", { minimumFractionDigits: 2, trailingZeroDisplay: "stripIfInteger" });
    expect(nf.formatToParts(1).map((part) => part.type)).toEqual(["integer"]);
    expect(partsString(nf.formatToParts(1))).toBe("1");
    expect(nf.formatToParts(1.5).map((part) => part.type)).toEqual(["integer", "decimal", "fraction"]);
    expect(partsString(nf.formatToParts(1.5))).toBe("1.50");
  });

  // ar and he begin with a mark for the writing direction and not with the sign (#4130)
  for (const locale of ["en-US", "de", "sv", "ar", "ar-EG", "he", "et", "fa"]) {
    const isAvailable = new Intl.NumberFormat(locale).resolvedOptions().locale === locale;
    test.runIf(hasLocaleFormats && isAvailable)(`the parts of a negative accounting amount are the text of format: ${locale}`, () => {
      const nf = new Intl.NumberFormat(locale, { style: "currency", currency: "USD", currencySign: "accounting" });
      expect(partsString(nf.formatToParts(-1234.5))).toBe(nf.format(-1234.5));
    });
  }

  test.runIf(hasLocaleFormats)("the brackets of a negative accounting amount are literals", () => {
    const nf = new Intl.NumberFormat("en-US", { style: "currency", currency: "USD", currencySign: "accounting" });
    expect(nf.formatToParts(-987)).toEqual([
      { type: "literal", value: "(" },
      { type: "currency", value: "$" },
      { type: "integer", value: "987" },
      { type: "decimal", value: "." },
      { type: "fraction", value: "00" },
      { type: "literal", value: ")" },
    ]);
  });

  test.runIf(!hasLocaleFormats)("the parts of a negative accounting amount without ICU are the text of format", () => {
    const nf = new Intl.NumberFormat("en-US", { style: "currency", currency: "USD", currencySign: "accounting" });
    expect(partsString(nf.formatToParts(-1234.5))).toBe("-1234.5");
  });
});
