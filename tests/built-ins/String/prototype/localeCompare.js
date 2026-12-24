describe("String.prototype.localeCompare", () => {
  const hasFullICU = typeof Intl !== "undefined" &&
    new Intl.NumberFormat("en-US").format(NaN) === "NaN";
  test("returns 0 for equal strings", () => {
    expect("abc".localeCompare("abc")).toBe(0);
  });

  test("returns negative for string that sorts before", () => {
    expect("a".localeCompare("b")).toBe(-1);
  });

  test("returns positive for string that sorts after", () => {
    expect("b".localeCompare("a")).toBe(1);
  });

  test("empty strings are equal", () => {
    expect("".localeCompare("")).toBe(0);
  });

  test("empty string sorts before non-empty", () => {
    expect("".localeCompare("a")).toBe(-1);
  });

  test("case-sensitive comparison", () => {
    const result = "A".localeCompare("a");
    expect(result !== 0).toBe(true);
  });

  test("uses Intl.Collator options", () => {
    if (!hasFullICU) {
      expect(typeof "A".localeCompare("a", "en", { sensitivity: "base" })).toBe("number");
      expect("2".localeCompare("10", "en", { numeric: true }) > 0).toBe(true);
      return;
    }
    expect("A".localeCompare("a", "en", { sensitivity: "base" })).toBe(0);
    expect("2".localeCompare("10", "en", { numeric: true }) < 0).toBe(true);
  });

  test("object-coerces non-undefined options", () => {
    expect(() => "a".localeCompare("b", "en", null)).toThrow(TypeError);
    expect(typeof "a".localeCompare("b", "en", true)).toBe("number");
  });

  test("rejects invalid locale arguments", () => {
    expect(() => "a".localeCompare("b", null)).toThrow(TypeError);
    expect(() => "a".localeCompare("b", [NaN])).toThrow(TypeError);
    expect(() => "a".localeCompare("b", ["i"])).toThrow(RangeError);
    expect(() => "a".localeCompare("b", ["de_DE"])).toThrow(RangeError);
  });

  test("each call compares in the locale it names", () => {
    if (!hasFullICU) return;
    // German sorts \u00e4 with a, Swedish after z
    const results = [];
    for (const locale of ["de", "sv", "de", ["sv"], new Intl.Locale("de"), "sv", undefined, "sv"]) {
      results.push("\u00e4".localeCompare("z", locale));
    }
    expect(results).toEqual([-1, 1, -1, 1, -1, 1, "\u00e4".localeCompare("z"), 1]);
    expect("a".localeCompare("A", "en", { sensitivity: "base" })).toBe(0);
    expect("a".localeCompare("A", "en")).toBe(-1);
    expect("2".localeCompare("10", "en-u-kn-true")).toBe(-1);
    expect("2".localeCompare("10", "en")).toBe(1);
  });
});
