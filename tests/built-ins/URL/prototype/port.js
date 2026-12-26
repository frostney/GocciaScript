/*---
description: URL.prototype.port getter and setter
features: [URL]
---*/

describe("URL.prototype.port", () => {
  test("getter returns port string when port is present", () => {
    const url = new URL("https://example.com:8080/path");
    expect(url.port).toBe("8080");
  });

  test("getter returns empty string when no port specified", () => {
    const url = new URL("https://example.com/path");
    expect(url.port).toBe("");
  });

  test("default https port 443 returns empty string", () => {
    const url = new URL("https://example.com:443/path");
    expect(url.port).toBe("");
  });

  test("default http port 80 returns empty string", () => {
    const url = new URL("http://example.com:80/path");
    expect(url.port).toBe("");
  });

  test("non-default port on http is returned", () => {
    const url = new URL("http://example.com:8080/path");
    expect(url.port).toBe("8080");
  });

  test("setter updates the port", () => {
    const url = new URL("https://example.com/path");
    url.port = "3000";
    expect(url.port).toBe("3000");
  });

  test("setter with empty string clears port", () => {
    const url = new URL("https://example.com:8080/path");
    url.port = "";
    expect(url.port).toBe("");
  });

  test("href reflects updated port", () => {
    const url = new URL("https://example.com/path");
    url.port = "9090";
    expect(url.href).toBe("https://example.com:9090/path");
  });

  test("setting default port clears it from href", () => {
    const url = new URL("https://example.com:8080/path");
    url.port = "443";
    expect(url.port).toBe("");
    expect(url.href).toBe("https://example.com/path");
  });

  test("setter takes the digits before the first non-digit", () => {
    const url = new URL("http://example.net/p");
    url.port = "8080stuff";
    expect(url.href).toBe("http://example.net:8080/p");
  });

  test("setter takes the digits before a slash", () => {
    const url = new URL("http://example.net/p");
    url.port = "81/x";
    expect(url.port).toBe("81");
  });

  test("setter removes tabs and newlines from the value", () => {
    const url = new URL("https://domain.com:3000");
    url.port = "\n\t80\n\t80\n\t";
    expect(url.port).toBe("8080");
  });

  test("setter leaves the port for a value with no leading digit", () => {
    const url = new URL("http://example.net:8080/");
    url.port = "x1";
    expect(url.port).toBe("8080");
  });

  test("setter leaves the port for a value out of range", () => {
    const url = new URL("http://example.net:8080/");
    url.port = "65536";
    expect(url.port).toBe("8080");
  });

  test("setter does nothing on a URL with an empty host", () => {
    const url = new URL("sc:///");
    url.port = "12";
    expect(url.href).toBe("sc:///");
  });

  test("setter converts the value even on a URL that cannot have a port", () => {
    const url = new URL("sc:///");
    const value = { toString() { throw new RangeError("converted"); } };
    expect(() => { url.port = value; }).toThrow(RangeError);
  });

  test("setter does not remove spaces from the value", () => {
    const url = new URL("http://example.net:8080/");
    url.port = " 81";
    expect(url.port).toBe("8080");
  });
});

test("the port setter's value converts as a USVString: a Symbol is a TypeError and the URL stays", () => {
  const u = new URL("https://user:pw@example.com:8080/a?q#h");
  expect(() => { u.port = Symbol("v"); }).toThrow(TypeError);
  expect(() => { u.port = Object(Symbol("v")); }).toThrow(TypeError);
  expect(u.href).toBe("https://user:pw@example.com:8080/a?q#h");
});
