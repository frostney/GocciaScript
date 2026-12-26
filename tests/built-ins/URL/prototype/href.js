/*---
description: URL.prototype.href getter and setter
features: [URL]
---*/

describe("URL.prototype.href", () => {
  test("getter returns the full serialized URL", () => {
    const url = new URL("https://example.com/path?q=1#hash");
    expect(url.href).toBe("https://example.com/path?q=1#hash");
  });

  test("getter includes trailing slash for bare origin", () => {
    const url = new URL("https://example.com");
    expect(url.href).toBe("https://example.com/");
  });

  test("setter updates the entire URL", () => {
    const url = new URL("https://example.com/old");
    url.href = "https://other.org/new?x=2#frag";
    expect(url.href).toBe("https://other.org/new?x=2#frag");
    expect(url.hostname).toBe("other.org");
    expect(url.pathname).toBe("/new");
    expect(url.search).toBe("?x=2");
    expect(url.hash).toBe("#frag");
  });

  test("setter with just a different path updates href", () => {
    const url = new URL("https://example.com/old");
    url.href = "https://example.com/new";
    expect(url.href).toBe("https://example.com/new");
  });

  test("setter throws TypeError for invalid URL", () => {
    const url = new URL("https://example.com");
    expect(() => {
      url.href = "not-a-url";
    }).toThrow(TypeError);
  });

  test("href reflects changes made via other setters", () => {
    const url = new URL("https://example.com/path");
    url.pathname = "/updated";
    expect(url.href).toBe("https://example.com/updated");
  });

  test("a path that starts with an empty segment and has no host is written after /.", () => {
    const url = new URL("non-spec:/.//p");
    expect(url.href).toBe("non-spec:/.//p");
    expect(url.pathname).toBe("//p");
    expect(new URL("non-spec:/a/..//path").href).toBe("non-spec:/.//path");
    expect(new URL("..//path", "non-spec:/p").href).toBe("non-spec:/.//path");
    expect(new URL(url.href).href).toBe(url.href);
  });

  test("a URL with a host writes its path as it is", () => {
    expect(new URL("non-spec://h//p").href).toBe("non-spec://h//p");
  });
});

test("the href setter's value converts as a USVString: a Symbol is a TypeError and the URL stays", () => {
  const u = new URL("https://user:pw@example.com:8080/a?q#h");
  expect(() => { u.href = Symbol("v"); }).toThrow("Cannot convert a Symbol value to a string");
  expect(() => { u.href = Symbol("v"); }).toThrow(TypeError);
  expect(() => { u.href = Object(Symbol("v")); }).toThrow(TypeError);
  expect(u.href).toBe("https://user:pw@example.com:8080/a?q#h");
});
