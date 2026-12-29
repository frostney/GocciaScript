/*---
description: String.prototype.toUpperCase basic functionality
features: [String.prototype.toUpperCase]
---*/

test("String.prototype.toUpperCase converts to uppercase", () => {
  expect("hello".toUpperCase()).toBe("HELLO");
  expect("World".toUpperCase()).toBe("WORLD");
  expect("".toUpperCase()).toBe("");
});

test("String.prototype.toUpperCase maps Unicode characters", () => {
  expect("éöσ".toUpperCase()).toBe("ÉÖΣ");
});

test("String.prototype.toUpperCase applies Unicode special casing", () => {
  expect("\u00DF".toUpperCase()).toBe("SS");
});

test("String.prototype.toUpperCase coerces non-string receivers", () => {
  expect(String.prototype.toUpperCase.call(true)).toBe("TRUE");
});

test("String.prototype.toUpperCase maps Latin-1 special cases and long ASCII strings accurately", () => {
  expect("\u00B5\u00DF\u00E0\u00F6\u00F7\u00F8\u00FE\u00FF".toUpperCase()).toBe("\u039CSS\u00C0\u00D6\u00F7\u00D8\u00DE\u0178");
  const longAscii = "a".repeat(70000);
  expect(longAscii.toUpperCase()).toBe("A".repeat(70000));
});

test("String.prototype.toUpperCase maps the case pairs Unicode 18.0.0 adds", () => {
  // U+0277 LATIN SMALL LETTER CLOSED OMEGA gains U+A7DD as its uppercase in 18.0.0
  expect("\u0277".toUpperCase()).toBe("\uA7DD");
  expect("\uAB4B".toUpperCase()).toBe("\uAB6C");
  expect("\u{1DF41}".toUpperCase()).toBe("\u{1DF40}");
});
