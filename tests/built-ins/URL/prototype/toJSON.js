/*---
description: URL.prototype.toJSON
features: [URL]
---*/

describe("URL.prototype.toJSON", () => {
  test("is an enumerable, writable, configurable method", () => {
    const desc = Object.getOwnPropertyDescriptor(URL.prototype, "toJSON");
    expect(typeof desc.value).toBe("function");
    expect(desc.enumerable).toBe(true);
    expect(desc.writable).toBe(true);
    expect(desc.configurable).toBe(true);
    expect(desc.value.name).toBe("toJSON");
    expect(desc.value.length).toBe(0);
  });

  test("is not an own property of an instance", () => {
    expect(Object.hasOwn(new URL("https://a.example/"), "toJSON")).toBe(false);
  });

  test("toJSON returns the same value as href", () => {
    const url = new URL("https://example.com/path?q=1#hash");
    expect(url.toJSON()).toBe(url.href);
  });

  test("toJSON for bare origin URL", () => {
    const url = new URL("https://example.com");
    expect(url.toJSON()).toBe("https://example.com/");
  });

  test("toJSON equals toString", () => {
    const url = new URL("https://example.com/path?q=1");
    expect(url.toJSON()).toBe(url.toString());
  });

  test("toJSON after modifying the URL", () => {
    const url = new URL("https://example.com/old");
    url.pathname = "/new";
    url.search = "updated=true";
    expect(url.toJSON()).toBe(url.href);
  });

  test("JSON.stringify uses toJSON", () => {
    const url = new URL("https://example.com/path");
    const obj = { url };
    const parsed = JSON.parse(JSON.stringify(obj));
    expect(parsed.url).toBe(url.href);
  });
});
