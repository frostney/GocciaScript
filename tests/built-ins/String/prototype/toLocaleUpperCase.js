/*---
description: String.prototype.toLocaleUpperCase basic functionality
features: [String.prototype.toLocaleUpperCase]
---*/

describe("String.prototype.toLocaleUpperCase", () => {
  test("exists and maps through Unicode uppercase conversion", () => {
    expect("hello".toLocaleUpperCase()).toBe("HELLO");
    expect("éöσ".toLocaleUpperCase()).toBe("ÉÖΣ");
  });

  test("coerces non-string receivers", () => {
    expect(String.prototype.toLocaleUpperCase.call(true)).toBe("TRUE");
  });

  test("has function metadata", () => {
    expect(String.prototype.toLocaleUpperCase.name).toBe("toLocaleUpperCase");
    expect(String.prototype.toLocaleUpperCase.length).toBe(0);
  });

  test("preserves U+FFFF and U+FFFE with an explicit locale", () => {
    const result = "a\uFFFF\uFFFE".toLocaleUpperCase("en");
    expect(result.length).toBe(3);
    expect(result.charCodeAt(0)).toBe(0x41);
    expect(result.charCodeAt(1)).toBe(0xffff);
    expect(result.charCodeAt(2)).toBe(0xfffe);
  });

  test("preserves lone surrogates with an explicit locale", () => {
    expect("a\uD800".toLocaleUpperCase("en")).toBe("A\uD800");
  });

  test("preserves astral characters with an explicit locale", () => {
    expect("a\u{1F600}".toLocaleUpperCase("en")).toBe("A\u{1F600}");
  });

  test("applies Turkish and Lithuanian rules at the end of a long string", () => {
    for (const prefixLen of [16382, 16383, 16384, 16385]) {
      const prefix = "a".repeat(prefixLen);
      expect((prefix + "i").toLocaleUpperCase("tr")).toBe("A".repeat(prefixLen) + "\u0130");
      expect((prefix + "i\u0307").toLocaleUpperCase("lt")).toBe("A".repeat(prefixLen) + "I");
    }
  });

  test("drops the dot above a Lithuanian soft-dotted letter, past a long run of marks", () => {
    const marks = "\u0316".repeat(5000);
    expect(("i" + marks + "\u0307").toLocaleUpperCase("lt")).toBe("I" + marks);
    expect("j\u0307 \u012F\u0307 \u{1D422}\u0307".toLocaleUpperCase("lt")).toBe("J \u012E \u{1D422}");
    expect("a\u0307 i\u0301\u0307".toLocaleUpperCase("lt")).toBe("A\u0307 I\u0301\u0307");
  });

  test("a lone surrogate does not switch off a locale's mapping", () => {
    expect("i\ud800i".toLocaleUpperCase("tr")).toBe("\u0130\ud800\u0130");
    expect("\udc00i\u0307".toLocaleUpperCase("lt")).toBe("\udc00I");
  });
});
