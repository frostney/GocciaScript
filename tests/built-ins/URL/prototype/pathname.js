/*---
description: URL.prototype.pathname getter and setter
features: [URL]
---*/

describe("URL.prototype.pathname", () => {
  test("getter returns the path", () => {
    const url = new URL("https://example.com/foo/bar");
    expect(url.pathname).toBe("/foo/bar");
  });

  test("getter returns slash for bare origin URL", () => {
    const url = new URL("https://example.com");
    expect(url.pathname).toBe("/");
  });

  test("getter returns path with trailing slash", () => {
    const url = new URL("https://example.com/path/");
    expect(url.pathname).toBe("/path/");
  });

  test("getter does not include search or hash", () => {
    const url = new URL("https://example.com/path?q=1#hash");
    expect(url.pathname).toBe("/path");
  });

  test("setter updates the path", () => {
    const url = new URL("https://example.com/old");
    url.pathname = "/new/path";
    expect(url.pathname).toBe("/new/path");
  });

  test("setter adds leading slash if omitted", () => {
    const url = new URL("https://example.com/old");
    url.pathname = "new/path";
    expect(url.pathname).toBe("/new/path");
  });

  test("href reflects updated pathname", () => {
    const url = new URL("https://example.com/old?q=1");
    url.pathname = "/new";
    expect(url.href).toBe("https://example.com/new?q=1");
  });

  test("setting pathname to '/' results in slash", () => {
    const url = new URL("https://example.com/path");
    url.pathname = "/";
    expect(url.pathname).toBe("/");
  });

  test("setter percent-encodes non-ASCII as UTF-8", () => {
    const url = new URL("https://example.com/old");
    url.pathname = "/é/Ā/\u{1F600}";
    expect(url.pathname).toBe("/%C3%A9/%C4%80/%F0%9F%98%80");
  });

  test("setter keeps C0 controls and spaces at the ends of the value", () => {
    const url = new URL("https://example.com/old?q");
    url.pathname = "/a\u0001";
    expect(url.pathname).toBe("/a%01");
    url.pathname = "\u0000";
    expect(url.pathname).toBe("/%00");
    url.pathname = "/a \u001f";
    expect(url.pathname).toBe("/a%20%1F");
    expect(url.href).toBe("https://example.com/a%20%1F?q");
  });

  test("setter on a URL with no host keeps a control at the end of the value", () => {
    const url = new URL("non-spec:/old");
    url.pathname = "/a\u0001";
    expect(url.pathname).toBe("/a%01");
    expect(url.href).toBe("non-spec:/a%01");
  });

  test("setter percent-encodes ? and # in the value", () => {
    const url = new URL("http://example.net/a?q#f");
    url.pathname = "/b?c#d";
    expect(url.pathname).toBe("/b%3Fc%23d");
    expect(url.href).toBe("http://example.net/b%3Fc%23d?q#f");
  });

  test("setter reads backslashes and dot segments of a special URL's path", () => {
    const url = new URL("http://example.net/home");
    url.pathname = "\\a\\%2E\\b\\%2e.\\c";
    expect(url.pathname).toBe("/a/c");
  });

  test("setter with an empty value on a URL with no host leaves one empty segment", () => {
    const url = new URL("foo:/some/path");
    url.pathname = "";
    expect(url.href).toBe("foo:/");
  });

  test("setter on a URL with no host writes /. before a path that starts with an empty segment", () => {
    const url = new URL("sc:/a");
    url.pathname = "//x";
    expect(url.pathname).toBe("//x");
    expect(url.href).toBe("sc:/.//x");
  });

  test("setter converts the value even where it then does nothing", () => {
    const url = new URL("sc:opaque");
    const value = { toString() { throw new RangeError("converted"); } };
    expect(() => { url.pathname = value; }).toThrow(RangeError);
  });
});

test("the pathname setter's value converts as a USVString: a Symbol is a TypeError and the URL stays", () => {
  const u = new URL("https://user:pw@example.com:8080/a?q#h");
  expect(() => { u.pathname = Symbol("v"); }).toThrow(TypeError);
  expect(() => { u.pathname = Object(Symbol("v")); }).toThrow(TypeError);
  expect(u.href).toBe("https://user:pw@example.com:8080/a?q#h");
});
