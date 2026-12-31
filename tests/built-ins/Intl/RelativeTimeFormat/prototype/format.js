/*---
description: Intl.RelativeTimeFormat.prototype.format
features: [Intl]
---*/

const isIntl = typeof Intl !== "undefined";
// without ICU every locale resolves to English
const hasFullICU = isIntl && new Intl.NumberFormat("fr").resolvedOptions().locale === "fr";

describe.runIf(isIntl && typeof Intl.RelativeTimeFormat !== "undefined")("Intl.RelativeTimeFormat.prototype.format", () => {
  test("formats numeric relative values with localized direction and plural-sensitive units", () => {
    const rtf = new Intl.RelativeTimeFormat("en-US", { numeric: "always" });

    expect(rtf.format(-1, "day")).toBe("1 day ago");
    expect(rtf.format(1, "day")).toBe("in 1 day");
    expect(rtf.format(-2, "day")).toBe("2 days ago");
    expect(rtf.format(1000, "day")).toBe(hasFullICU ? "in 1,000 days" : `in ${new Intl.NumberFormat("en-US").format(1000)} days`);
  });

  test("formats numeric auto names when CLDR defines a relative literal", () => {
    const rtf = new Intl.RelativeTimeFormat("en-US", { numeric: "auto" });

    expect(rtf.format(-1, "day")).toBe("yesterday");
    expect(rtf.format(0, "day")).toBe("today");
    expect(rtf.format(1, "day")).toBe("tomorrow");
    expect(rtf.format(-2, "day")).toBe("2 days ago");
  });

  test("shortens a relative name with its style", () => {
    expect(new Intl.RelativeTimeFormat("en", { style: "short", numeric: "auto" }).format(-1, "year")).toBe("last yr.");
  });

  test("formats style-specific relative units", () => {
    const shortFormat = new Intl.RelativeTimeFormat("en-US", { style: "short" });
    const narrowFormat = new Intl.RelativeTimeFormat("en-US", { style: "narrow" });

    expect(shortFormat.format(2, "quarter")).toBe("in 2 qtrs.");
    expect(narrowFormat.format(-2, "quarter")).toBe("2q ago");
  });

  test("formats numbers with the resolved numbering system", () => {
    const optionFormat = new Intl.RelativeTimeFormat("en-US", { numberingSystem: "arab" });
    const localeFormat = new Intl.RelativeTimeFormat("en-US-u-nu-arabext");
    const icuFormat = new Intl.RelativeTimeFormat("fr", { numberingSystem: "arab" });

    if (!hasFullICU) {
      expect(typeof optionFormat.format(-1234, "day")).toBe("string");
      expect(typeof localeFormat.format(-1234, "day")).toBe("string");
      expect(typeof icuFormat.format(1234, "day")).toBe("string");
      return;
    }

    expect(optionFormat.format(-1234, "day")).toBe("\u0661\u066c\u0662\u0663\u0664 days ago");
    expect(localeFormat.format(-1234, "day")).toBe("\u06f1\u066c\u06f2\u06f3\u06f4 days ago");
    expect(icuFormat.format(1234, "day")).toBe("dans \u0661\u066c\u0662\u0663\u0664 jours");
  });

  // ICU 74 does not know the digits of "gara", and the text is the locale's own all the same
  test.runIf(hasFullICU && Intl.supportedValuesOf("numberingSystem").includes("gara"))("keeps the locale's words with every numbering system", () => {
    const three = new Intl.NumberFormat("de", { numberingSystem: "gara" }).format(3);
    expect(new Intl.RelativeTimeFormat("de", { numberingSystem: "gara" }).format(3, "day")).toBe(`in ${three} Tagen`);
    expect(new Intl.RelativeTimeFormat("de", { numberingSystem: "gara", numeric: "auto" }).format(1, "day")).toBe("morgen");
    expect(new Intl.RelativeTimeFormat("ar", { numberingSystem: "gara" }).format(2, "day")).toBe("خلال يومين");
  });

  test("reads -0 as the past, and as no distance at all with numeric auto", () => {
    expect(new Intl.RelativeTimeFormat("en").format(-0, "day")).toBe("0 days ago");
    expect(new Intl.RelativeTimeFormat("en").format(0, "day")).toBe("in 0 days");
    expect(new Intl.RelativeTimeFormat("en", { numeric: "auto" }).format(-0, "day")).toBe("today");
  });

  // ES2026 402 §18.5.2 PartitionRelativeTimePattern: a word is looked up by the value itself, not by what it rounds to
  test("uses a word for a whole number alone", () => {
    expect(new Intl.RelativeTimeFormat("en", { numeric: "auto" }).format(1.25, "day")).toBe("in 1.25 days");
    expect(new Intl.RelativeTimeFormat("en", { numeric: "auto" }).format(1.001, "day")).toBe(
      hasFullICU ? "in 1.001 days" : new Intl.RelativeTimeFormat("en").format(1.001, "day"),
    );
  });

  test.runIf(hasFullICU)("rounds the number as Intl.NumberFormat does", () => {
    expect(new Intl.RelativeTimeFormat("en").format(2.0005, "day")).toBe("in 2.001 days");
    expect(new Intl.RelativeTimeFormat("en").format(-0.0005, "day")).toBe("0.001 days ago");
  });

  test.runIf(hasFullICU)("formats a number longer than any usual text", () => {
    const number = new Intl.NumberFormat("en").format(1e308);
    expect(new Intl.RelativeTimeFormat("en").format(1e308, "second")).toBe(`in ${number} seconds`);
  });

  for (const [locale, value, unit, expected, options] of [
    // the plural form the number takes
    ["de", 1, "day", "in 1 Tag"],
    ["de", 3, "day", "in 3 Tagen"],
    ["fr", 1, "day", "dans 1 jour"],
    ["ru", 1, "day", "через 1 день"],
    ["ru", 3, "day", "через 3 дня"],
    ["ru", 5, "day", "через 5 дней"],
    ["ar", 2, "day", "خلال يومين"],
    ["ar", 3, "day", "خلال 3 أيام"],
    ["pl", 1000, "second", "za 1000 sekund"],
    // a region's or a script's own words
    ["pt-PT", 3, "day", "dentro de 3 dias"],
    ["pt-BR", 3, "day", "em 3 dias"],
    ["zh-TW", 3, "day", "3 天後"],
    ["sr-Latn-RS", 3, "day", "za 3 dana"],
    ["de-AT", 1, "day", "in 1 Tag"],
    ["nb-NO", 3, "day", "om 3 døgn"],
    ["nb-NO", -3, "day", "for 3 døgn siden"],
    // numeric and style
    ["de", 1, "day", "morgen", { numeric: "auto" }],
    ["de", 0, "day", "heute", { numeric: "auto" }],
    ["de", -2, "day", "vorgestern", { numeric: "auto" }],
    ["de", 3, "day", "in 3 Tagen", { numeric: "auto" }],
    ["es-MX", -1, "week", "la semana pasada", { numeric: "auto" }],
    ["cs", 3, "month", "za 3 měs.", { style: "short" }],
  ]) {
    const format = new Intl.RelativeTimeFormat(locale, options);
    // an ICU can lack a locale: without ICU all of them, on WebAssembly most
    const isAvailable = hasFullICU && format.resolvedOptions().locale === locale;

    test.runIf(isAvailable)(`${locale} ${JSON.stringify(options ?? {})}: ${value} ${unit} is ${expected}`, () => {
      expect(format.format(value, unit)).toBe(expected);
      expect(format.formatToParts(value, unit).map((part) => part.value).join("")).toBe(expected);
    });
  }
});
