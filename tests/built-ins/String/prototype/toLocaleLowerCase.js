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

  test("preserves Turkish and Greek context rules across piece boundaries", () => {
    for (const prefixLen of [16382, 16383, 16384, 16385]) {
      const prefix = "a".repeat(prefixLen);
      expect((prefix + "I\u0307b").toLocaleLowerCase("tr")).toBe(prefix + "ib");
      expect((prefix + "Ib").toLocaleLowerCase("tr")).toBe(prefix + "\u0131b");
      expect((prefix + "A\u03A3").toLocaleLowerCase("tr")).toBe(prefix + "a\u03C2");
      expect((prefix + "A\u03A3b").toLocaleLowerCase("tr")).toBe(prefix + "a\u03C3b");
    }
  });
});
