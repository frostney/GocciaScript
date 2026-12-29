/*---
description: String.prototype.toLowerCase converts to lowercase
features: [String.prototype.toLowerCase]
---*/

test("String.prototype.toLowerCase converts to lowercase", () => {
  expect("HELLO".toLowerCase()).toBe("hello");
  expect("WoRLd".toLowerCase()).toBe("world");
  expect("".toLowerCase()).toBe("");
});

test("String.prototype.toLowerCase maps Unicode characters", () => {
  expect("ÉÖΣ".toLowerCase()).toBe("éöς");
});

test("String.prototype.toLowerCase applies Unicode special casing", () => {
  expect("\u0130".toLowerCase()).toBe("i\u0307");
  expect("A\u03A3".toLowerCase()).toBe("a\u03C2");
  expect("A\u03A3B".toLowerCase()).toBe("a\u03C3b");
});

test("String.prototype.toLowerCase coerces non-string receivers", () => {
  expect(String.prototype.toLowerCase.call(true)).toBe("true");
});

test("String.prototype.toLowerCase preserves Final_Sigma across long runs of case-ignorable characters", () => {
  const ignorable = "\u0301".repeat(5000);
  expect(("A" + ignorable + "\u03A3" + ignorable).toLowerCase()).toBe("a" + ignorable + "\u03C2" + ignorable);
  expect(("A" + ignorable + "\u03A3" + ignorable + "B").toLowerCase()).toBe("a" + ignorable + "\u03C3" + ignorable + "b");
});

test("String.prototype.toLowerCase maps Latin-1 and long ASCII strings accurately", () => {
  expect("\u00C0\u00D6\u00D7\u00D8\u00DE\u00DF\u00B5\u00FF".toLowerCase()).toBe("\u00E0\u00F6\u00D7\u00F8\u00FE\u00DF\u00B5\u00FF");
  const longAscii = "A".repeat(70000);
  expect(longAscii.toLowerCase()).toBe("a".repeat(70000));
});

test("String.prototype.toLowerCase maps the case pairs Unicode 18.0.0 adds", () => {
  // U+A7DD LATIN CAPITAL LETTER CLOSED OMEGA is new in 18.0.0, lowercase U+0277
  expect("\uA7DD".toLowerCase()).toBe("\u0277");
  expect("\uAB6C".toLowerCase()).toBe("\uAB4B");
  expect("\u{1DF40}".toLowerCase()).toBe("\u{1DF41}");
});
