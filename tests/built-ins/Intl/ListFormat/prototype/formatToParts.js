/*---
description: Intl.ListFormat.prototype.formatToParts
features: [Intl]
---*/

const isIntl = typeof Intl !== "undefined";

const partsString = (parts) => parts.map((part) => part.value).join("");

describe.runIf(isIntl && typeof Intl.ListFormat !== "undefined")("Intl.ListFormat.prototype.formatToParts", () => {
  test("decomposes a conjunction list into element and literal parts", () => {
    const lf = new Intl.ListFormat("en-US", { style: "long", type: "conjunction" });
    const parts = lf.formatToParts(["A", "B", "C"]);

    expect(parts).toEqual([
      { type: "element", value: "A" },
      { type: "literal", value: ", " },
      { type: "element", value: "B" },
      { type: "literal", value: ", and " },
      { type: "element", value: "C" },
    ]);
    expect(partsString(parts)).toBe(lf.format(["A", "B", "C"]));
  });

  test("uses locale-specific disjunction literals", () => {
    const lf = new Intl.ListFormat("en-US", { style: "long", type: "disjunction" });
    const parts = lf.formatToParts(["A", "B", "C"]);

    expect(parts.map((part) => part.value)).toEqual(["A", ", ", "B", ", or ", "C"]);
    expect(parts.map((part) => part.type)).toEqual(["element", "literal", "element", "literal", "element"]);
  });

  test("does not confuse element text with list separators", () => {
    const lf = new Intl.ListFormat("en-US", { style: "long", type: "conjunction" });
    const parts = lf.formatToParts(["A", "and"]);

    expect(parts).toEqual([
      { type: "element", value: "A" },
      { type: "literal", value: " and " },
      { type: "element", value: "and" },
    ]);
  });

  test("gives a long list an element part for each item, in order", () => {
    const items = Array.from({ length: 1000 }, (_, i) => (i % 3 === 0 ? ", and " : "item " + i));
    for (const [type, last] of [["conjunction", ", and "], ["disjunction", ", or "]]) {
      const parts = new Intl.ListFormat("en-US", { type }).formatToParts(items);
      expect(parts.filter((part) => part.type === "element").map((part) => part.value)).toEqual(items);
      expect(parts.filter((_, i) => i % 2 === 1)).toEqual(items.slice(1).map((_, i) =>
        ({ type: "literal", value: i === items.length - 2 ? last : ", " })));
    }
  });

  test("formats undefined as an empty parts list", () => {
    const lf = new Intl.ListFormat("en-US");
    expect(lf.formatToParts(undefined)).toEqual([]);
  });

  test("preserves U+FFFF and U+FFFE in element parts", () => {
    const lf = new Intl.ListFormat("en-US", { type: "conjunction", style: "long" });
    expect(lf.formatToParts(["\uFFFF", "\uFFFE"])).toEqual([
      { type: "element", value: "\uFFFF" },
      { type: "literal", value: " and " },
      { type: "element", value: "\uFFFE" },
    ]);
  });

  test("preserves accented and astral element parts", () => {
    const lf = new Intl.ListFormat("en-US");
    expect(lf.formatToParts(["\u00e9", "\u{1F600}"])).toEqual([
      { type: "element", value: "\u00e9" },
      { type: "literal", value: " and " },
      { type: "element", value: "\u{1F600}" },
    ]);
  });

  const isAvailable = (locale) => new Intl.ListFormat(locale).resolvedOptions().locale === locale;

  // Chinese and narrow Japanese lists of units have no separator (#4126)
  for (const [locale, style] of [["zh", "long"], ["zh", "narrow"], ["ja", "narrow"]]) {
    test.runIf(isAvailable(locale))(`gives each item a part where ${locale} ${style} puts nothing between them`, () => {
      const lf = new Intl.ListFormat(locale, { type: "unit", style });
      expect(lf.formatToParts(["a", "b", "b"])).toEqual([
        { type: "element", value: "a" },
        { type: "element", value: "b" },
        { type: "element", value: "b" },
      ]);
    });
  }

  test.runIf(isAvailable("zh"))("gives an empty item no part where nothing is between the items", () => {
    const lf = new Intl.ListFormat("zh", { type: "unit" });
    expect(lf.formatToParts(["a", "", "b"])).toEqual([
      { type: "element", value: "a" },
      { type: "element", value: "b" },
    ]);
  });
});
