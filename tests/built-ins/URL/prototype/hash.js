/*---
description: URL.prototype.hash getter and setter
features: [URL]
---*/

describe("URL.prototype.hash", () => {
  test("getter returns fragment with leading hash", () => {
    const url = new URL("https://example.com/path#section");
    expect(url.hash).toBe("#section");
  });

  test("getter returns empty string when no fragment", () => {
    const url = new URL("https://example.com/path");
    expect(url.hash).toBe("");
  });

  test("getter returns empty string when no fragment but search present", () => {
    const url = new URL("https://example.com/path?q=1");
    expect(url.hash).toBe("");
  });

  test("setter updates the fragment", () => {
    const url = new URL("https://example.com/path");
    url.hash = "#newfrag";
    expect(url.hash).toBe("#newfrag");
  });

  test("setter adds hash prefix if omitted", () => {
    const url = new URL("https://example.com/path");
    url.hash = "section2";
    expect(url.hash).toBe("#section2");
  });

  test("setter with empty string clears fragment", () => {
    const url = new URL("https://example.com/path#section");
    url.hash = "";
    expect(url.hash).toBe("");
  });

  test("href reflects updated hash", () => {
    const url = new URL("https://example.com/path?q=1");
    url.hash = "bottom";
    expect(url.href).toBe("https://example.com/path?q=1#bottom");
  });

  test("clearing hash removes it from href", () => {
    const url = new URL("https://example.com/path#top");
    url.hash = "";
    expect(url.href).toBe("https://example.com/path");
  });

  test("setter percent-encodes non-ASCII as UTF-8", () => {
    const url = new URL("https://example.com/");
    url.hash = "#éĀ\u{1F600}";
    expect(url.hash).toBe("#%C3%A9%C4%80%F0%9F%98%80");
  });

  test("setter removes tabs and newlines from the value", () => {
    const url = new URL("http://h/");
    url.hash = "a\nb\tc";
    expect(url.hash).toBe("#abc");
  });
});

test("the hash setter's value converts as a USVString: a Symbol is a TypeError and the URL stays", () => {
  const u = new URL("https://user:pw@example.com:8080/a?q#h");
  expect(() => { u.hash = Symbol("v"); }).toThrow(TypeError);
  expect(() => { u.hash = Object(Symbol("v")); }).toThrow(TypeError);
  expect(u.href).toBe("https://user:pw@example.com:8080/a?q#h");
});
