/*---
description: URL.prototype.search getter and setter
features: [URL]
---*/

describe("URL.prototype.search", () => {
  test("getter returns query string with leading question mark", () => {
    const url = new URL("https://example.com/path?q=1&r=2");
    expect(url.search).toBe("?q=1&r=2");
  });

  test("getter returns empty string when no query", () => {
    const url = new URL("https://example.com/path");
    expect(url.search).toBe("");
  });

  test("getter does not include the hash fragment", () => {
    const url = new URL("https://example.com/path?q=1#hash");
    expect(url.search).toBe("?q=1");
  });

  test("setter updates the search string", () => {
    const url = new URL("https://example.com/path");
    url.search = "?key=value";
    expect(url.search).toBe("?key=value");
  });

  test("setter with string without leading question mark adds it", () => {
    const url = new URL("https://example.com/path");
    url.search = "key=value";
    expect(url.search).toBe("?key=value");
  });

  test("setter with empty string clears the query", () => {
    const url = new URL("https://example.com/path?q=1");
    url.search = "";
    expect(url.search).toBe("");
  });

  test("href reflects updated search", () => {
    const url = new URL("https://example.com/path?old=1");
    url.search = "new=2";
    expect(url.href).toBe("https://example.com/path?new=2");
  });

  test("clearing search removes question mark from href", () => {
    const url = new URL("https://example.com/path?q=1");
    url.search = "";
    expect(url.href).toBe("https://example.com/path");
  });

  test("setter percent-encodes non-ASCII as UTF-8", () => {
    const url = new URL("https://example.com/");
    url.search = "?q=éĀ\u{1F600}";
    expect(url.search).toBe("?q=%C3%A9%C4%80%F0%9F%98%80");
  });

  test("setter removes tabs and newlines from the value", () => {
    const url = new URL("http://h/");
    url.search = "a\tb\nc";
    expect(url.search).toBe("?abc");
  });

  test("setter percent-encodes # in the value and keeps the fragment", () => {
    const url = new URL("http://h/#f");
    url.search = "a#c";
    expect(url.href).toBe("http://h/?a%23c#f");
  });
});

test("the search setter's value converts as a USVString: a Symbol is a TypeError and the URL stays", () => {
  const u = new URL("https://user:pw@example.com:8080/a?q#h");
  expect(() => { u.search = Symbol("v"); }).toThrow(TypeError);
  expect(() => { u.search = Object(Symbol("v")); }).toThrow(TypeError);
  expect(u.href).toBe("https://user:pw@example.com:8080/a?q#h");
});
