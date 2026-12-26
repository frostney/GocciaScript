/*---
description: URL.prototype.hostname getter and setter
features: [URL]
---*/

describe("URL.prototype.hostname", () => {
  test("getter returns hostname without port", () => {
    const url = new URL("https://example.com:8080/path");
    expect(url.hostname).toBe("example.com");
  });

  test("getter returns hostname for URL without port", () => {
    const url = new URL("https://example.com/path");
    expect(url.hostname).toBe("example.com");
  });

  test("getter returns IP address hostname", () => {
    const url = new URL("https://192.168.1.1/path");
    expect(url.hostname).toBe("192.168.1.1");
  });

  test("setter updates only the hostname, not port", () => {
    const url = new URL("https://example.com:8080/path");
    url.hostname = "other.org";
    expect(url.hostname).toBe("other.org");
    expect(url.port).toBe("8080");
  });

  test("setter leaves the URL unchanged for a value with a port", () => {
    const url = new URL("https://example.com/path");
    // the hostname state returns failure at a ":" when the hostname setter runs it
    url.hostname = "other.org:9000";
    expect(url.hostname).toBe("example.com");
    expect(url.href).toBe("https://example.com/path");
  });

  test("href reflects updated hostname", () => {
    const url = new URL("https://example.com/path");
    url.hostname = "newhost.com";
    expect(url.href).toBe("https://newhost.com/path");
  });

  test("href with port reflects updated hostname", () => {
    const url = new URL("https://example.com:3000/path");
    url.hostname = "other.org";
    expect(url.href).toBe("https://other.org:3000/path");
  });

  test("setter ignores what follows a host and keeps the path", () => {
    const url = new URL("http://example.net/p");
    url.hostname = "example.com/x";
    expect(url.href).toBe("http://example.com/p");
  });

  test("setter on a file URL turns localhost into the empty host", () => {
    const url = new URL("file://h/p");
    url.hostname = "localhost";
    expect(url.href).toBe("file:///p");
  });

  test("setter converts the value even where it then does nothing", () => {
    const url = new URL("sc:opaque");
    const value = { toString() { throw new RangeError("converted"); } };
    expect(() => { url.hostname = value; }).toThrow(RangeError);
  });
});

test("the hostname setter's value converts as a USVString: a Symbol is a TypeError and the URL stays", () => {
  const u = new URL("https://user:pw@example.com:8080/a?q#h");
  expect(() => { u.hostname = Symbol("v"); }).toThrow(TypeError);
  expect(() => { u.hostname = Object(Symbol("v")); }).toThrow(TypeError);
  expect(u.href).toBe("https://user:pw@example.com:8080/a?q#h");
});
