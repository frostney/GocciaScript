/*---
description: URL.prototype.toString
features: [URL]
---*/

describe("URL.prototype.toString", () => {
  test("is an enumerable, writable, configurable method", () => {
    const desc = Object.getOwnPropertyDescriptor(URL.prototype, "toString");
    expect(typeof desc.value).toBe("function");
    expect(desc.enumerable).toBe(true);
    expect(desc.writable).toBe(true);
    expect(desc.configurable).toBe(true);
    expect(desc.value.name).toBe("toString");
    expect(desc.value.length).toBe(0);
  });

  test("is not an own property of an instance", () => {
    expect(Object.hasOwn(new URL("https://a.example/"), "toString")).toBe(false);
  });

  test("toString returns the same value as href", () => {
    const url = new URL("https://example.com/path?q=1#hash");
    expect(url.toString()).toBe(url.href);
  });

  test("toString for bare origin URL", () => {
    const url = new URL("https://example.com");
    expect(url.toString()).toBe("https://example.com/");
  });

  test("toString after modifying pathname", () => {
    const url = new URL("https://example.com/old");
    url.pathname = "/new";
    expect(url.toString()).toBe(url.href);
  });

  test("toString after modifying search", () => {
    const url = new URL("https://example.com/path");
    url.search = "x=1";
    expect(url.toString()).toBe(url.href);
  });

  test("toString after modifying hash", () => {
    const url = new URL("https://example.com/path");
    url.hash = "section";
    expect(url.toString()).toBe(url.href);
  });

  test("toString reflects full URL with credentials", () => {
    const url = new URL("https://user:pass@example.com/path");
    expect(url.toString()).toBe(url.href);
  });
});
