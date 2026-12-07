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

  test("formats undefined as an empty parts list", () => {
    const lf = new Intl.ListFormat("en-US");
    expect(lf.formatToParts(undefined)).toEqual([]);
  });

  test("preserves U+FFFF and U+FFFE in conjunction element parts", () => {
    const lf = new Intl.ListFormat("en-US", { type: "conjunction", style: "long" });
    expect(lf.formatToParts(["\uFFFF", "\uFFFE"])).toEqual([
      { type: "element", value: "\uFFFF" },
      { type: "literal", value: " and " },
      { type: "element", value: "\uFFFE" },
    ]);
  });

  test("preserves U+FFFF and U+FFFE in disjunction element parts", () => {
    const lf = new Intl.ListFormat("en-US", { type: "disjunction", style: "long" });
    expect(lf.formatToParts(["\uFFFF", "\uFFFE"])).toEqual([
      { type: "element", value: "\uFFFF" },
      { type: "literal", value: " or " },
      { type: "element", value: "\uFFFE" },
    ]);
  });

  test("preserves U+FFFF and U+FFFE in unit element parts", () => {
    const lf = new Intl.ListFormat("en-US", { type: "unit", style: "narrow" });
    expect(lf.formatToParts(["\uFFFF", "\uFFFE"])).toEqual([
      { type: "element", value: "\uFFFF" },
      { type: "literal", value: " " },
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
});
