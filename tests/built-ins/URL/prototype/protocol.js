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

  test("setter keeps a special scheme special and a non-special one non-special", () => {
    const special = new URL("http://h/");
    special.protocol = "foo";
    expect(special.protocol).toBe("http:");
    const other = new URL("foo://h/");
    other.protocol = "https";
    expect(other.protocol).toBe("foo:");
    other.protocol = "view-source+foo";
    expect(other.href).toBe("view-source+foo://h/");
  });

  test("setter does not make a URL with credentials or a port a file URL", () => {
    const url = new URL("http://u@h/");
    url.protocol = "file";
    expect(url.protocol).toBe("http:");
    const withPort = new URL("http://h:8080/");
    withPort.protocol = "file";
    expect(withPort.protocol).toBe("http:");
  });

  test("setter clears a port that is the new scheme's default", () => {
    const url = new URL("http://h:443/");
    url.protocol = "https";
    expect(url.port).toBe("");
    expect(url.href).toBe("https://h/");
  });
});
