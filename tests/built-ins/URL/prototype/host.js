/*---
description: URL.prototype.host getter and setter
features: [URL]
---*/

describe("URL.prototype.host", () => {
  test("getter returns hostname without port when no port", () => {
    const url = new URL("https://example.com/path");
    expect(url.host).toBe("example.com");
  });

  test("getter returns hostname:port when port is present", () => {
    const url = new URL("https://example.com:8080/path");
    expect(url.host).toBe("example.com:8080");
  });

  test("getter omits default https port 443", () => {
    const url = new URL("https://example.com:443/path");
    expect(url.host).toBe("example.com");
  });

  test("getter omits default http port 80", () => {
    const url = new URL("http://example.com:80/path");
    expect(url.host).toBe("example.com");
  });

  test("setter updates hostname", () => {
    const url = new URL("https://example.com/path");
    url.host = "other.org";
    expect(url.hostname).toBe("other.org");
    expect(url.port).toBe("");
  });

  test("setter updates hostname and port together", () => {
    const url = new URL("https://example.com/path");
    url.host = "other.org:9000";
    expect(url.hostname).toBe("other.org");
    expect(url.port).toBe("9000");
  });

  test("href reflects updated host", () => {
    const url = new URL("https://example.com/path");
    url.host = "newhost.com:3000";
    expect(url.href).toBe("https://newhost.com:3000/path");
  });

  test("setter keeps the port when the value has none", () => {
    const url = new URL("http://example.net:8080/p");
    url.host = "example.com";
    expect(url.href).toBe("http://example.com:8080/p");
  });

  test("setter takes the digits before the first non-digit as the port", () => {
    const url = new URL("http://example.net/p");
    url.host = "example.com:8080stuff";
    expect(url.href).toBe("http://example.com:8080/p");
  });

  test("setter keeps the host it set and the old port when the port is out of range", () => {
    const url = new URL("http://example.net:8080/p");
    url.host = "example.com:65536";
    expect(url.href).toBe("http://example.com:8080/p");
  });

  test("setter ignores what follows the host and keeps the path", () => {
    const url = new URL("http://example.net/p?q");
    url.host = "example.com/other";
    expect(url.href).toBe("http://example.com/p?q");
  });

  test("setter leaves a URL with credentials with its host when the value is empty", () => {
    const url = new URL("sc://user@h/");
    url.host = "";
    expect(url.href).toBe("sc://user@h/");
  });

  test("setter leaves a URL with a port with its host when the value is empty", () => {
    const url = new URL("sc://h:1/");
    url.host = "";
    expect(url.href).toBe("sc://h:1/");
  });

  test("setter on a file URL turns localhost into the empty host", () => {
    const url = new URL("file://h/p");
    url.host = "localhost";
    expect(url.href).toBe("file:///p");
  });

  test("setter on a file URL leaves the host for a value that is not a host", () => {
    const url = new URL("file://h/p");
    url.host = "h2:80";
    expect(url.href).toBe("file://h/p");
  });

  test("setter converts the value even where it then does nothing", () => {
    const url = new URL("sc:opaque");
    const value = { toString() { throw new RangeError("converted"); } };
    expect(() => { url.host = value; }).toThrow(RangeError);
  });
});

test("the host setter's value converts as a USVString: a Symbol is a TypeError and the URL stays", () => {
  const u = new URL("https://user:pw@example.com:8080/a?q#h");
  expect(() => { u.host = Symbol("v"); }).toThrow(TypeError);
  expect(() => { u.host = Object(Symbol("v")); }).toThrow(TypeError);
  expect(u.href).toBe("https://user:pw@example.com:8080/a?q#h");
});
