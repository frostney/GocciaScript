/*---
description: URL.prototype.password getter and setter
features: [URL]
---*/

describe("URL.prototype.password", () => {
  test("getter returns password from URL", () => {
    const url = new URL("https://user:pass@example.com");
    expect(url.password).toBe("pass");
  });

  test("getter returns empty string when no password", () => {
    const url = new URL("https://example.com");
    expect(url.password).toBe("");
  });

  test("getter returns empty string when only username is present", () => {
    const url = new URL("https://user@example.com");
    expect(url.password).toBe("");
  });

  test("setter updates the password", () => {
    const url = new URL("https://user@example.com");
    url.password = "secret";
    expect(url.password).toBe("secret");
  });

  test("setter encodes special characters in password", () => {
    const url = new URL("https://user@example.com");
    url.password = "p@ss word";
    expect(url.password).toBe("p%40ss%20word");
  });

  test("setter with empty string clears password", () => {
    const url = new URL("https://user:pass@example.com");
    url.password = "";
    expect(url.password).toBe("");
  });

  test("href reflects updated password", () => {
    const url = new URL("https://user@example.com/path");
    url.password = "newpass";
    expect(url.href).toBe("https://user:newpass@example.com/path");
  });

  test("setter percent-encodes non-ASCII as UTF-8", () => {
    const url = new URL("https://u@example.com/");
    url.password = "üĀ\u{1F600}";
    expect(url.password).toBe("%C3%BC%C4%80%F0%9F%98%80");
  });

  test("setter does nothing on a URL with an empty host", () => {
    const url = new URL("sc:///");
    url.password = "x";
    expect(url.href).toBe("sc:///");
  });

  test("the first : of the whole userinfo starts the password, whichever @ follows it", () => {
    const url = new URL("http://::@c@d:2");
    expect(url.username).toBe("");
    expect(url.password).toBe("%3A%40c");
    expect(new URL("http://u:p@q@h/").password).toBe("p%40q");
  });

  test("setter converts the value even where it then does nothing", () => {
    const url = new URL("sc:///");
    const value = { toString() { throw new RangeError("converted"); } };
    expect(() => { url.password = value; }).toThrow(RangeError);
  });
});

test("the password setter's value converts as a USVString: a Symbol is a TypeError and the URL stays", () => {
  const u = new URL("https://user:pw@example.com:8080/a?q#h");
  expect(() => { u.password = Symbol("v"); }).toThrow(TypeError);
  expect(() => { u.password = Object(Symbol("v")); }).toThrow(TypeError);
  expect(u.href).toBe("https://user:pw@example.com:8080/a?q#h");
});
