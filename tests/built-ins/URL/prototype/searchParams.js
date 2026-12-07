/*---
description: URL.prototype.searchParams getter
features: [URL, URLSearchParams]
---*/

describe("URL.prototype.searchParams", () => {
  test("returns a URLSearchParams object", () => {
    const url = new URL("https://example.com/path?a=1&b=2");
    const params = url.searchParams;
    expect(params instanceof URLSearchParams).toBe(true);
  });

  test("searchParams reflects existing query string", () => {
    const url = new URL("https://example.com/path?a=1&b=2");
    expect(url.searchParams.get("a")).toBe("1");
    expect(url.searchParams.get("b")).toBe("2");
  });

  test("empty query gives empty searchParams", () => {
    const url = new URL("https://example.com/path");
    expect(url.searchParams.get("a")).toBe(null);
  });

  test("modifying searchParams updates url.search", () => {
    const url = new URL("https://example.com/path?a=1");
    url.searchParams.set("a", "2");
    expect(url.search).toBe("?a=2");
  });

  test("appending to searchParams updates url.search", () => {
    const url = new URL("https://example.com/path");
    url.searchParams.append("x", "hello");
    expect(url.search).toBe("?x=hello");
  });

  test("deleting from searchParams updates url.search", () => {
    const url = new URL("https://example.com/path?a=1&b=2");
    url.searchParams.delete("a");
    expect(url.search).toBe("?b=2");
  });

  test("setting url.search updates searchParams", () => {
    const url = new URL("https://example.com/path?a=1");
    url.search = "?b=99";
    expect(url.searchParams.get("b")).toBe("99");
    expect(url.searchParams.get("a")).toBe(null);
  });

  test("returns same object on repeated access", () => {
    const url = new URL("https://example.com/path?a=1");
    const p1 = url.searchParams;
    const p2 = url.searchParams;
    expect(p1).toBe(p2);
  });

  test("a query that starts with ? keeps it as part of the first name", () => {
    const url = new URL("??a=b&c=d", "http://example.org/foo/bar");
    expect(url.search).toBe("??a=b&c=d");
    expect(url.searchParams.get("?a")).toBe("b");
    expect(url.searchParams.toString()).toBe("%3Fa=b&c=d");
  });

  test("preserves raw U+FFFF in query value", () => {
    const url = new URL("http://h/?a=\uFFFF");
    expect(url.searchParams.get("a")).toBe("\uFFFF");
    expect(url.searchParams.toString()).toBe("a=%EF%BF%BF");
  });

  test("preserves raw U+FFFE in query value", () => {
    const url = new URL("http://h/?a=\uFFFE");
    expect(url.searchParams.get("a")).toBe("\uFFFE");
    expect(url.searchParams.toString()).toBe("a=%EF%BF%BE");
  });

  test("preserves percent-encoded U+FFFF in query name and value", () => {
    const url = new URL("http://h/?%EF%BF%BF=%EF%BF%BF");
    expect(url.searchParams.get("\uFFFF")).toBe("\uFFFF");
    expect(url.searchParams.toString()).toBe("%EF%BF%BF=%EF%BF%BF");
  });

  test("preserves percent-encoded U+FFFE in query name and value", () => {
    const url = new URL("http://h/?%EF%BF%BE=%EF%BF%BE");
    expect(url.searchParams.get("\uFFFE")).toBe("\uFFFE");
    expect(url.searchParams.toString()).toBe("%EF%BF%BE=%EF%BF%BE");
  });

  test("setting url.search preserves U+FFFE and U+FFFF in searchParams", () => {
    const url = new URL("http://h/");
    url.search = "?a=\uFFFF&b=\uFFFE";
    expect(url.searchParams.get("a")).toBe("\uFFFF");
    expect(url.searchParams.get("b")).toBe("\uFFFE");
  });
});
