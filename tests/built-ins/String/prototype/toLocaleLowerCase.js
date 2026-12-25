/*---
description: String.prototype.toLocaleLowerCase basic functionality
features: [String.prototype.toLocaleLowerCase]
---*/

describe("String.prototype.toLocaleLowerCase", () => {
  test("exists and maps through Unicode lowercase conversion", () => {
    expect("HELLO".toLocaleLowerCase()).toBe("hello");
    const lower = "ÉÖΣ".toLocaleLowerCase();
    expect(lower === "éöς" || lower === "éöσ").toBe(true);
  });

  test("coerces non-string receivers", () => {
    expect(String.prototype.toLocaleLowerCase.call(true)).toBe("true");
    expect(() => String.prototype.toLocaleLowerCase.call(null)).toThrow(
      TypeError
    );
    expect(() => String.prototype.toLocaleLowerCase.call(undefined)).toThrow(
      TypeError
    );
  });

  test("has function metadata", () => {
    expect(String.prototype.toLocaleLowerCase.name).toBe("toLocaleLowerCase");
    expect(String.prototype.toLocaleLowerCase.length).toBe(0);
  });

  test("preserves U+FFFF and U+FFFE with an explicit locale", () => {
    const result = "A\uFFFF\uFFFE".toLocaleLowerCase("en");
    expect(result.length).toBe(3);
    expect(result.charCodeAt(0)).toBe(0x61);
    expect(result.charCodeAt(1)).toBe(0xffff);
    expect(result.charCodeAt(2)).toBe(0xfffe);
  });

  test("preserves lone surrogates with an explicit locale", () => {
    expect("A\uD800".toLocaleLowerCase("en")).toBe("a\uD800");
  });

  test("preserves astral characters with an explicit locale", () => {
    expect("A\u{1F600}".toLocaleLowerCase("en")).toBe("a\u{1F600}");
  });

  test("applies Turkish and Greek context rules at the end of a long string", () => {
    for (const prefixLen of [16382, 16383, 16384, 16385]) {
      const prefix = "a".repeat(prefixLen);
      expect((prefix + "I\u0307b").toLocaleLowerCase("tr")).toBe(prefix + "ib");
      expect((prefix + "Ib").toLocaleLowerCase("tr")).toBe(prefix + "\u0131b");
      expect((prefix + "A\u03A3").toLocaleLowerCase("tr")).toBe(prefix + "a\u03C2");
      expect((prefix + "A\u03A3b").toLocaleLowerCase("tr")).toBe(prefix + "a\u03C3b");
    }
  });

  test("looks past a long run of marks for the dot after a Turkish or Lithuanian I", () => {
    const marks = "\u0316".repeat(5000);
    expect(("I" + marks + "\u0307").toLocaleLowerCase("tr")).toBe("i" + marks);
    expect(("I" + marks + "\u0301\u0307").toLocaleLowerCase("tr")).toBe("\u0131" + marks + "\u0301\u0307");
    expect(("I" + marks).toLocaleLowerCase("tr")).toBe("\u0131" + marks);
    expect(("I" + marks + "\u0301").toLocaleLowerCase("lt")).toBe("i\u0307" + marks + "\u0301");
    expect(("I" + marks + "a").toLocaleLowerCase("lt")).toBe("i" + marks + "a");
  });

  test("keeps the dot of a Lithuanian i, j and i with ogonek under an accent", () => {
    expect("I\u0300 J\u0301 \u012E\u0303".toLocaleLowerCase("lt")).toBe("i\u0307\u0300 j\u0307\u0301 \u012F\u0307\u0303");
    expect("\u00CC\u00CD\u0128".toLocaleLowerCase("lt")).toBe("i\u0307\u0300i\u0307\u0301i\u0307\u0303");
    expect("IJ\u012E".toLocaleLowerCase("lt")).toBe("ij\u012F");
  });

  test("maps a text of sigmas alone with a locale's rules", () => {
    expect("\u03a3".repeat(5000).toLocaleLowerCase("lt")).toBe("\u03c3".repeat(4999) + "\u03c2");
  });

  test("a lone surrogate does not switch off a locale's mapping", () => {
    expect("I\ud800".toLocaleLowerCase("tr")).toBe("\u0131\ud800");
    expect("\udc00I\u0307I".toLocaleLowerCase("az")).toBe("\udc00i\u0131");
    expect("I\ud800\u0307".toLocaleLowerCase("tr")).toBe("\u0131\ud800\u0307");
    expect("A\u03a3\ud800\u03a3".toLocaleLowerCase("tr")).toBe("a\u03c2\ud800\u03c3");
    expect("\ud800\ud800".toLocaleLowerCase("lt")).toBe("\ud800\ud800");
  });
});
