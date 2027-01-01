/*---
description: Intl.RelativeTimeFormat.prototype.formatToParts
features: [Intl]
---*/

const isIntl = typeof Intl !== "undefined";
// without ICU every locale resolves to English
const hasFullICU = isIntl && new Intl.NumberFormat("fr").resolvedOptions().locale === "fr";

const partsString = (parts) => parts.map((part) => part.value).join("");

describe.runIf(isIntl && typeof Intl.RelativeTimeFormat !== "undefined")("Intl.RelativeTimeFormat.prototype.formatToParts", () => {
  test("decomposes the numeric value and annotates it with the unit", () => {
    const rtf = new Intl.RelativeTimeFormat("en-US");
    const parts = rtf.formatToParts(-1, "day");

    if (!hasFullICU) {
      expect(partsString(parts)).toBe(rtf.format(-1, "day"));
      return;
    }

    expect(parts[0].type).toBe("integer");
    expect(parts[0].value).toBe("1");
    expect(parts[0].unit).toBe("day");
    expect(parts[1].type).toBe("literal");
    expect(parts[1].unit).toBe(undefined);
    expect(partsString(parts)).toBe(rtf.format(-1, "day"));
  });

  test("decomposes fractional numeric values", () => {
    const rtf = new Intl.RelativeTimeFormat("en-US");
    const parts = rtf.formatToParts(1234.5, "day");
    const numericParts = parts.filter((part) => part.type !== "literal");

    if (!hasFullICU) {
      expect(partsString(parts)).toBe(rtf.format(1234.5, "day"));
      return;
    }

    expect(numericParts.map((part) => part.type)).toEqual(["integer", "group", "integer", "decimal", "fraction"]);
    expect(numericParts.map((part) => part.value)).toEqual(["1", ",", "234", ".", "5"]);
    expect(numericParts.every((part) => part.unit === "day")).toBe(true);
    expect(partsString(parts)).toBe(rtf.format(1234.5, "day"));
  });

  test("decomposes numbers with the resolved numbering system", () => {
    const rtf = new Intl.RelativeTimeFormat("en-US", { numberingSystem: "arab" });
    const numericParts = rtf.formatToParts(-1234, "day").filter((part) => part.type !== "literal");

    if (!hasFullICU) {
      expect(partsString(rtf.formatToParts(-1234, "day"))).toBe(rtf.format(-1234, "day"));
      return;
    }

    expect(numericParts.map((part) => part.type)).toEqual(["integer", "group", "integer"]);
    expect(numericParts.map((part) => part.value)).toEqual(["\u0661", "\u066c", "\u0662\u0663\u0664"]);
    expect(numericParts.every((part) => part.unit === "day")).toBe(true);

    const icuParts = new Intl.RelativeTimeFormat("fr", { numberingSystem: "arab" }).formatToParts(1234, "day");
    expect(icuParts.map((part) => part.type)).toEqual(["literal", "integer", "group", "integer", "literal"]);
    expect(icuParts.map((part) => part.value)).toEqual(["dans ", "\u0661", "\u066c", "\u0662\u0663\u0664", " jours"]);
    expect(icuParts.filter((part) => part.type !== "literal").every((part) => part.unit === "day")).toBe(true);
  });

  test.runIf(hasFullICU)("puts the text around the number in literal parts", () => {
    expect(new Intl.RelativeTimeFormat("de").formatToParts(-3, "month")).toEqual([
      { type: "literal", value: "vor " },
      { type: "integer", value: "3", unit: "month" },
      { type: "literal", value: " Monaten" },
    ]);
    expect(new Intl.RelativeTimeFormat("ja").formatToParts(2, "hour")[0]).toEqual({ type: "integer", value: "2", unit: "hour" });
  });

  test.runIf(hasFullICU)("returns one literal where the locale's words hold no number", () => {
    // Arabic has a dual: "in two days" names no 2
    expect(new Intl.RelativeTimeFormat("ar").formatToParts(2, "day")).toEqual([{ type: "literal", value: "خلال يومين" }]);
  });

  const words = new Intl.RelativeTimeFormat("nb", { style: "narrow", numeric: "auto" });
  test.runIf(hasFullICU && words.resolvedOptions().locale === "nb")("returns one literal for a word that holds a digit", () => {
    for (const value of [-2, 2]) {
      expect(words.formatToParts(value, "day")).toEqual([{ type: "literal", value: words.format(value, "day") }]);
      expect(words.format(value, "day").includes("2")).toBe(true);
    }
    expect(words.formatToParts(3, "day").some((part) => part.type === "integer")).toBe(true);
    const newer = new Intl.RelativeTimeFormat("nb", { style: "narrow", numeric: "auto", numberingSystem: "gara" });
    expect(newer.formatToParts(2, "day")).toEqual([{ type: "literal", value: words.format(2, "day") }]);
    const english = new Intl.RelativeTimeFormat("en", { numeric: "auto" }).formatToParts(2, "day");
    expect(english.map((part) => part.type)).toEqual(["literal", "integer", "literal"]);
  });

  // ICU 74 does not know the digits of "gara"
  test.runIf(hasFullICU)("finds the number with every numbering system", () => {
    for (const locale of ["ar", "de"]) {
      const weeks = new Intl.RelativeTimeFormat(locale, { style: "short", numeric: "auto", numberingSystem: "gara" });
      const parts = weeks.formatToParts(2, "week");
      expect([locale, parts.map((part) => part.type)]).toEqual([locale, ["literal", "integer", "literal"]]);
      expect(parts[1].unit).toBe("week");
      expect(partsString(parts)).toBe(weeks.format(2, "week"));
    }
  });

  test("returns literal relative names for numeric auto", () => {
    const rtf = new Intl.RelativeTimeFormat("en-US", { numeric: "auto" });
    const parts = rtf.formatToParts(-1, "day");

    expect(parts).toEqual([{ type: "literal", value: "yesterday" }]);
    expect(partsString(parts)).toBe(rtf.format(-1, "day"));
  });
});
