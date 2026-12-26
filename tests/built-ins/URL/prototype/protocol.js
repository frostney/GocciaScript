/*---
description: URL.prototype.protocol getter and setter
features: [URL]
---*/

describe("URL.prototype.protocol", () => {
  test("getter returns scheme with colon for https", () => {
    const url = new URL("https://example.com");
    expect(url.protocol).toBe("https:");
  });

  test("getter returns scheme with colon for http", () => {
    const url = new URL("http://example.com");
    expect(url.protocol).toBe("http:");
  });

  test("getter returns scheme with colon for ftp", () => {
    const url = new URL("ftp://example.com/file");
    expect(url.protocol).toBe("ftp:");
  });

  test("setter updates the scheme", () => {
    const url = new URL("https://example.com/path");
    url.protocol = "http:";
    expect(url.protocol).toBe("http:");
    expect(url.href).toBe("http://example.com/path");
  });

  test("setter accepts scheme without colon", () => {
    const url = new URL("https://example.com/path");
    url.protocol = "http";
    expect(url.protocol).toBe("http:");
  });

  test("setter updates origin when protocol changes", () => {
    const url = new URL("https://example.com");
    url.protocol = "http:";
    expect(url.origin).toBe("http://example.com");
  });

  test("setter removes tabs and newlines from the value", () => {
    const url = new URL("http://test/");
    url.protocol = "h\r\ntt\tps";
    expect(url.href).toBe("https://test/");
  });

  test("setter keeps a special scheme special", () => {
    const url = new URL("http://h/");
    url.protocol = "foo";
    expect(url.protocol).toBe("http:");
  });

  test("setter keeps a non-special scheme non-special", () => {
    const url = new URL("foo://h/");
    url.protocol = "https";
    expect(url.protocol).toBe("foo:");
  });

  test("setter changes a non-special scheme to another non-special one", () => {
    const url = new URL("foo://h/");
    url.protocol = "view-source+foo";
    expect(url.href).toBe("view-source+foo://h/");
  });

  test("setter does not make a URL with credentials a file URL", () => {
    const url = new URL("http://u@h/");
    url.protocol = "file";
    expect(url.protocol).toBe("http:");
  });

  test("setter does not make a URL with a port a file URL", () => {
    const url = new URL("http://h:8080/");
    url.protocol = "file";
    expect(url.protocol).toBe("http:");
  });

  test("setter clears a port that is the new scheme's default", () => {
    const url = new URL("http://h:443/");
    url.protocol = "https";
    expect(url.port).toBe("");
    expect(url.href).toBe("https://h/");
  });

  test("setter keeps the scheme of a file URL with an empty host", () => {
    const url = new URL("file:///p");
    url.protocol = "http";
    expect(url.href).toBe("file:///p");
  });

  test("setter changes the scheme of a file URL with a host", () => {
    const url = new URL("file://h/p");
    url.protocol = "http";
    expect(url.href).toBe("http://h/p");
  });
});

test("the protocol setter's value converts as a USVString: a Symbol is a TypeError and the URL stays", () => {
  const u = new URL("https://user:pw@example.com:8080/a?q#h");
  expect(() => { u.protocol = Symbol("v"); }).toThrow(TypeError);
  expect(() => { u.protocol = Object(Symbol("v")); }).toThrow(TypeError);
  expect(u.href).toBe("https://user:pw@example.com:8080/a?q#h");
});
