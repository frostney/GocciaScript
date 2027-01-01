/*---
description: Intl.NumberFormat.prototype.format
features: [Intl]
---*/

const isIntl = typeof Intl !== "undefined";
const hasFullICU = isIntl && new Intl.NumberFormat("en-US").format(NaN) === "NaN";
// without ICU a number has no locale's format
const hasLocaleFormats = isIntl && new Intl.NumberFormat("en-US").format(1234) === "1,234";

describe.runIf(isIntl)("Intl.NumberFormat.prototype.format", () => {
  test("format is an accessor property on the prototype", () => {
    const desc = Object.getOwnPropertyDescriptor(Intl.NumberFormat.prototype, "format");
    expect(typeof desc.get).toBe("function");
    expect(desc.set).toBe(undefined);
    expect(desc.value).toBe(undefined);
    expect(desc.enumerable).toBe(false);
    expect(desc.configurable).toBe(true);
  });

  test("format getter returns a cached bound function", () => {
    const nf = new Intl.NumberFormat("en-US");
    const first = nf.format;
    const second = nf.format;

    expect(typeof first).toBe("function");
    expect(first).toBe(second);
    expect(first(1234)).toBe(nf.format(1234));
    expect(Object.prototype.hasOwnProperty.call(nf, "format")).toBe(false);
  });

  test("format getter creates distinct functions for distinct instances", () => {
    const first = new Intl.NumberFormat("en-US").format;
    const second = new Intl.NumberFormat("en-US").format;

    expect(first === second).toBe(false);
  });

  test("format returns a string", () => {
    const nf = new Intl.NumberFormat("en-US");
    const result = nf.format(1234.56);
    expect(typeof result).toBe("string");
  });

  test("format converts omitted and undefined values to NaN", () => {
    const nf = new Intl.NumberFormat("en-US");
    if (!hasFullICU) {
      expect(typeof nf.format()).toBe("string");
      expect(typeof nf.format(undefined)).toBe("string");
      return;
    }
    expect(nf.format()).toBe("NaN");
    expect(nf.format(undefined)).toBe("NaN");
  });

  test("format includes grouping separator for large numbers", () => {
    const nf = new Intl.NumberFormat("en-US");
    const result = nf.format(1234567);
    expect(result.includes(",")).toBe(true);
  });

  test("format applies numberingSystem through ICU", () => {
    if (!hasFullICU) {
      expect(typeof new Intl.NumberFormat("en-US", { numberingSystem: "arab" }).format(12345)).toBe("string");
      return;
    }
    expect(new Intl.NumberFormat("en-US", { numberingSystem: "arab" }).format(12345)).toBe("\u0661\u0662\u066c\u0663\u0664\u0665");
    expect(new Intl.NumberFormat("en-US", { numberingSystem: "arabext" }).format(12345)).toBe("\u06f1\u06f2\u066c\u06f3\u06f4\u06f5");
  });

  test("format takes the numbering system for a tag of any shape", () => {
    if (!hasFullICU) return;
    const arab = "\u0661\u0662\u066c\u0663\u0664\u0665";
    expect(new Intl.NumberFormat("ar-u-nu-arab").format(12345)).toBe(arab);
    for (const tag of ["en-t-ja", "en-x-twain", "en-u-ca-buddhist", "en-u-ca-buddhist-nu-latn-t-ja", "en-Latn-US-u-nu-thai"]) {
      expect(new Intl.NumberFormat(tag, { numberingSystem: "arab" }).format(12345)).toBe(arab);
      expect(new Intl.NumberFormat(tag, { numberingSystem: "latn" }).format(12345)).toBe("12,345");
    }
  });

  test("currency format produces a string containing the currency symbol", () => {
    const nf = new Intl.NumberFormat("en-US", { style: "currency", currency: "USD" });
    const result = nf.format(9.99);
    expect(result.includes("$")).toBe(true);
  });

  test("format accepts BigInt values without losing precision", () => {
    const value = 123456789012345678901234567890n;

    expect(new Intl.NumberFormat("en-US", { useGrouping: false }).format(value)).toBe(
      "123456789012345678901234567890"
    );
    expect(new Intl.NumberFormat("de-DE").format(value)).toBe(
      "123.456.789.012.345.678.901.234.567.890"
    );
  });

  test("format rounds strings beyond the Number range to the infinities", () => {
    const nf = new Intl.NumberFormat("en-US");
    const infinity = nf.format(Infinity);
    const negativeInfinity = nf.format(-Infinity);
    // the midpoint between Number.MAX_VALUE and 2 ** 1024, and one unit below it
    const barelyTooBig = "0x" + "fffffffffffffc" + "0".repeat(242);
    const almostTooBig = "0x" + "fffffffffffffb" + "f".repeat(242);

    expect(nf.format(barelyTooBig)).toBe(infinity);
    expect(nf.format(almostTooBig)).not.toBe(infinity);
    expect(nf.format("0o" + "1777777777777777776" + "0".repeat(323))).toBe(infinity);
    expect(nf.format("0b" + "1".repeat(54) + "0".repeat(970))).toBe(infinity);
    expect(nf.format("1e400")).toBe(infinity);
    expect(nf.format("-1e400")).toBe(negativeInfinity);
    // Number.MAX_VALUE is 1.7976931348623157e308; the midpoint to 2 ** 1024 lies between these two
    expect(nf.format("1.7976931348623158e308")).not.toBe(infinity);
    expect(nf.format("1.7976931348623159e308")).toBe(infinity);
    expect(nf.format(BigInt(barelyTooBig))).not.toBe(infinity);
  });

  test("format keeps the exact digits of a non-decimal string above 2 ** 53", () => {
    const nf = new Intl.NumberFormat("en-US");
    expect(nf.format("0x20000000000001")).toBe("9,007,199,254,740,993");
    expect(nf.format("0b1" + "0".repeat(52) + "1")).toBe("9,007,199,254,740,993");
    expect(nf.format("0o400000000000000001")).toBe("9,007,199,254,740,993");
  });

  test("format rounds strings below the smallest Number to zero", () => {
    const nf = new Intl.NumberFormat("en-US");
    expect(nf.format("1e-400")).toBe("0");
    expect(nf.format("-1e-400")).toBe(nf.format(-0));
    const scientific = new Intl.NumberFormat("en-US", { notation: "scientific" });
    expect(scientific.format("1e-400")).toBe("0E0");
    expect(scientific.format("-1e-400")).toBe("-0E0");
  });

  test("percent format produces a string containing the percent sign", () => {
    const nf = new Intl.NumberFormat("en-US", { style: "percent" });
    const result = nf.format(0.75);
    expect(result.includes("%")).toBe(true);
  });

  test("format preserves negative zero", () => {
    if (!hasFullICU) {
      expect(typeof new Intl.NumberFormat("en-US").format(-0)).toBe("string");
      return;
    }
    expect(new Intl.NumberFormat("en-US").format(-0)).toBe("-0");
    expect(new Intl.NumberFormat("en-US", {
      minimumFractionDigits: 2,
      maximumFractionDigits: 2,
    }).format(-0)).toBe("-0.00");
    expect(new Intl.NumberFormat("en-US", {
      maximumFractionDigits: 1,
      signDisplay: "exceptZero",
    }).format(-0.01)).toBe("0");
  });

  test("format treats NaN as unsigned for signDisplay", () => {
    if (!hasFullICU) {
      expect(typeof new Intl.NumberFormat("en-US", { signDisplay: "auto" }).format(NaN)).toBe("string");
      return;
    }
    expect(new Intl.NumberFormat("en-US", { signDisplay: "auto" }).format(NaN)).toBe("NaN");
    expect(new Intl.NumberFormat("en-US", { signDisplay: "always" }).format(NaN)).toBe("+NaN");
    expect(new Intl.NumberFormat("en-US", { signDisplay: "never" }).format(NaN)).toBe("NaN");
    expect(new Intl.NumberFormat("en-US", { signDisplay: "exceptZero" }).format(NaN)).toBe("NaN");
    expect(new Intl.NumberFormat("en-US", { notation: "scientific" }).format(NaN)).toBe("NaN");
    expect(new Intl.NumberFormat("en-US", { notation: "engineering" }).format(NaN)).toBe("NaN");
    expect(new Intl.NumberFormat("en-US", { notation: "compact" }).format(NaN)).toBe("NaN");
  });

  test("significant digit formatting keeps plain decimal precision", () => {
    if (!hasFullICU) {
      expect(typeof new Intl.NumberFormat("en-US", {
        useGrouping: false,
        minimumSignificantDigits: 1,
      }).format(0.00000123)).toBe("string");
      return;
    }
    expect(new Intl.NumberFormat("en-US", {
      useGrouping: false,
      minimumSignificantDigits: 1,
    }).format(0.00000123)).toBe("0.00000123");

    expect(new Intl.NumberFormat("en-US", {
      useGrouping: false,
      minimumSignificantDigits: 1,
    }).format(1234567890123456)).toBe("1234567890123456");
  });

  test("lessPrecision chooses the less precise mixed digit result", () => {
    const nf = new Intl.NumberFormat("en-US", {
      useGrouping: false,
      roundingPriority: "lessPrecision",
      minimumFractionDigits: 1,
      maximumFractionDigits: 3,
      minimumSignificantDigits: 3,
      maximumSignificantDigits: 3,
    });
    if (!hasFullICU) {
      expect(typeof nf.format(1)).toBe("string");
      return;
    }
    expect(nf.format(1)).toBe("1.00");
    expect(nf.format(1.23456)).toBe("1.23");
  });

  test("morePrecision chooses the more precise mixed digit result", () => {
    const nf = new Intl.NumberFormat("en-US", {
      useGrouping: false,
      roundingPriority: "morePrecision",
      minimumFractionDigits: 1,
      maximumFractionDigits: 3,
      minimumSignificantDigits: 3,
      maximumSignificantDigits: 3,
    });
    expect(nf.format(1)).toBe("1.0");
    expect(nf.format(1.23456)).toBe("1.235");
  });

  test("large roundingIncrement values round on the fraction digit grid", () => {
    if (!hasFullICU) {
      expect(typeof new Intl.NumberFormat("en-US", {
        useGrouping: false,
        roundingIncrement: 1000,
        minimumFractionDigits: 3,
        maximumFractionDigits: 3,
      }).format(1.0005)).toBe("string");
      return;
    }
    expect(new Intl.NumberFormat("en-US", {
      useGrouping: false,
      roundingIncrement: 1000,
      minimumFractionDigits: 3,
      maximumFractionDigits: 3,
    }).format(1.0005)).toBe("1.000");

    expect(new Intl.NumberFormat("en-US", {
      useGrouping: false,
      roundingIncrement: 2500,
      minimumFractionDigits: 3,
      maximumFractionDigits: 3,
    }).format(1.5)).toBe("2.500");
  });

  test("notation options use ICU skeleton formatting", () => {
    if (!hasFullICU) {
      expect(typeof new Intl.NumberFormat("en-US", {
        notation: "scientific",
        maximumFractionDigits: 2,
      }).format(12345)).toBe("string");
      return;
    }
    expect(new Intl.NumberFormat("en-US", {
      notation: "scientific",
      maximumFractionDigits: 2,
    }).format(12345)).toBe("1.23E4");

    expect(new Intl.NumberFormat("en-US", {
      notation: "engineering",
      maximumFractionDigits: 2,
    }).format(12345)).toBe("12.35E3");

    expect(new Intl.NumberFormat("en-US", {
      notation: "compact",
      useGrouping: false,
    }).format(1234)).toBe("1.2K");

    expect(new Intl.NumberFormat("en-US", {
      notation: "compact",
      compactDisplay: "long",
      useGrouping: false,
    }).format(1234)).toBe("1.2 thousand");
  });

  test("en-IN compact notation uses K for thousands", () => {
    const nf = new Intl.NumberFormat("en-IN", { notation: "compact" });

    expect(nf.format(1000)).toBe("1K");
    expect(nf.format(10000)).toBe("10K");
    expect(nf.format(100000)).toBe("1L");
  });

  test("zh-TW uses traditional compact notation data", () => {
    const nf = new Intl.NumberFormat("zh-TW", { notation: "compact" });

    if (!hasFullICU) {
      expect(typeof nf.format(987654321)).toBe("string");
      return;
    }

    expect(nf.resolvedOptions().locale).toBe("zh-TW");
    expect(nf.format(987654321)).toBe("9.9\u5104");
  });

  // ECMA-402 16.5.2 FormatNumericToString: a whole rounded number drops its fraction digits
  test.runIf(hasFullICU)("trailingZeroDisplay stripIfInteger drops the fraction digits of a whole rounded number", () => {
    const strip = { minimumFractionDigits: 2, trailingZeroDisplay: "stripIfInteger" };
    expect(new Intl.NumberFormat("en", strip).format(1)).toBe("1");
    expect(new Intl.NumberFormat("en", strip).format(1.5)).toBe("1.50");
    expect(new Intl.NumberFormat("en", strip).format(-0)).toBe("-0");
    expect(new Intl.NumberFormat("en", strip).format(1234567)).toBe("1,234,567");
    expect(new Intl.NumberFormat("en", strip).format(12345678901234567890n)).toBe("12,345,678,901,234,567,890");
    expect(new Intl.NumberFormat("en", strip).format("1.000000000000000000001")).toBe("1");
    expect(new Intl.NumberFormat("en", { minimumFractionDigits: 2, trailingZeroDisplay: "auto" }).format(1)).toBe("1.00");

    // the test is on the rounded number, not the input
    const twoDigits = { minimumFractionDigits: 2, maximumFractionDigits: 2, trailingZeroDisplay: "stripIfInteger" };
    expect(new Intl.NumberFormat("en", twoDigits).format(1.001)).toBe("1");
    expect(new Intl.NumberFormat("en", twoDigits).format(0.999)).toBe("1");
  });

  test.runIf(hasFullICU)("trailingZeroDisplay stripIfInteger applies to every rounding type and style", () => {
    const format = (options, value) =>
      new Intl.NumberFormat("en", { ...options, trailingZeroDisplay: "stripIfInteger" }).format(value);
    expect(format({ minimumSignificantDigits: 4 }, 5)).toBe("5");
    expect(format({ minimumSignificantDigits: 4 }, 5.5)).toBe("5.500");
    expect(format({ minimumFractionDigits: 2, maximumFractionDigits: 2, roundingIncrement: 50 }, 1.24)).toBe("1");
    expect(format({ minimumFractionDigits: 2, maximumFractionDigits: 2, roundingIncrement: 50 }, 1.74)).toBe("1.50");
    expect(format({
      minimumFractionDigits: 2, maximumFractionDigits: 2,
      minimumSignificantDigits: 4, maximumSignificantDigits: 4, roundingPriority: "morePrecision",
    }, 3)).toBe("3");
    expect(format({
      minimumFractionDigits: 2, maximumFractionDigits: 2,
      minimumSignificantDigits: 2, maximumSignificantDigits: 2, roundingPriority: "lessPrecision",
    }, 1)).toBe("1");
    expect(format({ style: "currency", currency: "USD" }, 42)).toBe("$42");
    expect(format({ style: "currency", currency: "USD" }, 42.5)).toBe("$42.50");
    expect(format({ style: "percent", minimumFractionDigits: 1 }, 0.25)).toBe("25%");
    expect(format({ notation: "compact", minimumFractionDigits: 2 }, 1000)).toBe("1K");
    expect(format({ notation: "compact", minimumFractionDigits: 2 }, 1500)).toBe("1.50K");
    expect(format({ notation: "scientific", minimumFractionDigits: 2 }, 1000)).toBe("1E3");
    expect(format({ maximumFractionDigits: 0 }, 1.5)).toBe("2");
  });

  // ES2026 402 §16.5.11 GetNumberFormatPattern takes the accounting pattern from the locale's data (#4130)
  for (const [locale, text] of [
    ["en-US", "($1,234.50)"],
    ["ja", "($1,234.50)"],
    ["de", "-1.234,50\u00A0$"],
    ["sv", "\u22121\u00A0234,50\u00A0US$"],
    ["et", "(1234,50\u00A0$)"],
  ]) {
    const isAvailable = new Intl.NumberFormat(locale).resolvedOptions().locale === locale;
    test.runIf(hasLocaleFormats && isAvailable)(`currencySign accounting follows the locale: ${locale} gives ${text}`, () => {
      const nf = new Intl.NumberFormat(locale, { style: "currency", currency: "USD", currencySign: "accounting" });
      expect(nf.format(-1234.5)).toBe(text);
    });
  }

  for (const [signDisplay, texts] of [
    ["auto", ["($987.00)", "($0.00)", "$0.00", "$987.00"]],
    ["always", ["($987.00)", "($0.00)", "+$0.00", "+$987.00"]],
    ["exceptZero", ["($987.00)", "$0.00", "$0.00", "+$987.00"]],
    ["negative", ["($987.00)", "$0.00", "$0.00", "$987.00"]],
    ["never", ["$987.00", "$0.00", "$0.00", "$987.00"]],
  ]) {
    test.runIf(hasLocaleFormats)(`currencySign accounting works with signDisplay ${signDisplay}`, () => {
      const options = { style: "currency", currency: "USD", currencySign: "accounting", signDisplay };
      const nf = new Intl.NumberFormat("en-US", options);
      expect([-987, -0.0001, 0, 987].map((value) => nf.format(value))).toEqual(texts);
    });
  }

  test.runIf(!hasLocaleFormats)("currencySign accounting without ICU gives a plain number", () => {
    const nf = new Intl.NumberFormat("en-US", { style: "currency", currency: "USD", currencySign: "accounting" });
    expect(nf.format(-1234.5)).toBe("-1234.5");
  });
});
