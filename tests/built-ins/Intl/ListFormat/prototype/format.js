/*---
description: Intl.ListFormat.prototype.format
features: [Intl]
---*/

const isIntl = typeof Intl !== "undefined";

describe.runIf(isIntl && typeof Intl.ListFormat !== "undefined")("Intl.ListFormat.prototype.format", () => {
  test("formats a three-element list with conjunction", () => {
    const lf = new Intl.ListFormat("en", { style: "long", type: "conjunction" });
    const result = lf.format(["a", "b", "c"]);
    expect(result).toBe("a, b, and c");
  });

  test("formats a two-element list with conjunction", () => {
    const lf = new Intl.ListFormat("en", { style: "long", type: "conjunction" });
    const result = lf.format(["a", "b"]);
    expect(result).toBe("a and b");
  });

  test("formats a single-element list", () => {
    const lf = new Intl.ListFormat("en", { style: "long", type: "conjunction" });
    const result = lf.format(["a"]);
    expect(result).toBe("a");
  });

  test("formats an empty list as empty string", () => {
    const lf = new Intl.ListFormat("en");
    const result = lf.format([]);
    expect(result).toBe("");
  });

  test("formats undefined as an empty list", () => {
    const lf = new Intl.ListFormat("en");
    expect(lf.format(undefined)).toBe("");
  });

  test("format returns a string", () => {
    const lf = new Intl.ListFormat("en");
    expect(typeof lf.format(["x", "y"])).toBe("string");
  });

  test("preserves U+FFFF and U+FFFE in formatted output", () => {
    const lf = new Intl.ListFormat("en", { type: "conjunction", style: "long" });
    expect(lf.format(["\uFFFF", "\uFFFE"])).toBe("\uFFFF and \uFFFE");
  });

  test("preserves lone surrogate elements", () => {
    const lf = new Intl.ListFormat("en");
    const result = lf.format(["\uD800", "a"]);
    expect(result.charCodeAt(0)).toBe(0xd800);
    expect(result).toBe("\uD800 and a");
  });

  test("preserves accented and astral elements", () => {
    const lf = new Intl.ListFormat("en");
    expect(lf.format(["\u00e9", "\u{1F600}"])).toBe("\u00e9 and \u{1F600}");
  });
});
