/*---
description: URL.prototype.username getter and setter
features: [URL]
---*/

describe("URL.prototype.username", () => {
  test("getter returns username from URL", () => {
    const url = new URL("https://user@example.com");
    expect(url.username).toBe("user");
  });

  test("getter returns empty string when no username", () => {
    const url = new URL("https://example.com");
    expect(url.username).toBe("");
  });

  test("getter returns username when both username and password are present", () => {
    const url = new URL("https://user:pass@example.com");
    expect(url.username).toBe("user");
  });

  test("setter updates the username", () => {
    const url = new URL("https://example.com");
    url.username = "newuser";
    expect(url.username).toBe("newuser");
  });

  test("setter encodes special characters in username", () => {
    const url = new URL("https://example.com");
    url.username = "user name";
    expect(url.username).toBe("user%20name");
  });

  test("setter with empty string clears username", () => {
    const url = new URL("https://user@example.com");
    url.username = "";
    expect(url.username).toBe("");
  });

  test("href reflects updated username", () => {
    const url = new URL("https://example.com/path");
    url.username = "admin";
    expect(url.href).toBe("https://admin@example.com/path");
  });

  test("setter percent-encodes non-ASCII as UTF-8", () => {
    const url = new URL("https://example.com/");
    url.username = "üĀ\u{1F600}";
    expect(url.username).toBe("%C3%BC%C4%80%F0%9F%98%80");
  });

  test("setter does nothing on a URL with an empty host", () => {
    const url = new URL("sc:///");
    url.username = "x";
    expect(url.href).toBe("sc:///");
  });

  test("the parts before every @ of the userinfo are kept", () => {
    expect(new URL("https://@test@test@example:800/").username).toBe("%40test%40test");
    expect(new URL("https://@@@example").username).toBe("%40%40");
    expect(new URL("foo://a@b@host/").username).toBe("a%40b");
  });

  test("^ in a userinfo is percent-encoded, by the parser and the setter", () => {
    expect(new URL("http://u^v@h/").username).toBe("u%5Ev");
    const url = new URL("https://example.com/");
    url.username = "a^b";
    expect(url.username).toBe("a%5Eb");
  });

  test("setter converts the value even where it then does nothing", () => {
    const url = new URL("sc:///");
    const value = { toString() { throw new RangeError("converted"); } };
    expect(() => { url.username = value; }).toThrow(RangeError);
  });
});

test("the username setter's value converts as a USVString: a Symbol is a TypeError and the URL stays", () => {
  const u = new URL("https://user:pw@example.com:8080/a?q#h");
  expect(() => { u.username = Symbol("v"); }).toThrow(TypeError);
  expect(() => { u.username = Object(Symbol("v")); }).toThrow(TypeError);
  expect(u.href).toBe("https://user:pw@example.com:8080/a?q#h");
});
