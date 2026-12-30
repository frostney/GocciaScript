/*---
description: fetch rejects with PermissionDenied when the net capability is not granted
features: [fetch]
---*/

describe("fetch without allowed hosts", () => {
  test("rejects with PermissionDenied when no allowed hosts are configured", async () => {
    await expect(fetch("http://example.com")).rejects.toThrow(PermissionDenied);
  });

  test("error message names the capability and the host", async () => {
    let caught = false;
    try {
      await fetch("http://example.com");
    } catch (e) {
      caught = true;
      expect(e.message).toBe("net: example.com");
      expect(e.capability).toBe("net");
      expect(e.scope).toBe("example.com");
    }
    expect(caught).toBe(true);
  });

  test("a non-default port is part of the denied scope", async () => {
    let message = "";
    try {
      await fetch("http://localhost:3000/api");
    } catch (e) {
      message = e.message;
    }
    expect(message).toBe("net: localhost:3000");
  });

  test("rejects with PermissionDenied with URL object when no hosts allowed", async () => {
    const url = new URL("http://example.com/path");
    await expect(fetch(url)).rejects.toThrow(PermissionDenied);
  });

  test("a non-ASCII host is denied whole, in its UTS #46 ToASCII form", async () => {
    const hosts = [
      ["ex\u00e4mple.test", "xn--exmple-cua.test"],
      ["ex\u0100mple.test", "xn--exmple-4za.test"],
      ["\u65e5\u672c.test", "xn--wgv71a.test"],
    ];
    for (const [host, checked] of hosts) {
      let caught;
      try {
        await fetch(`http://${host}/a`);
      } catch (e) {
        caught = e;
      }
      expect(caught instanceof PermissionDenied).toBe(true);
      expect(caught.message).toBe(`net: ${checked}`);
      expect(caught.scope).toBe(checked);
    }
  });

  test("a host ToASCII refuses is no host to judge: the URL does not parse", async () => {
    // a zero width joiner outside the context it needs
    let caught;
    try {
      await fetch("http://ex\u200dmple.test/a");
    } catch (e) {
      caught = e;
    }
    expect(caught instanceof PermissionDenied).toBe(false);
    expect(caught instanceof TypeError).toBe(true);
    expect(caught.message).toBe("Invalid fetch URL: 'http://ex\u200dmple.test/a' is not a valid URL");
  });

  test("the host judged is the one the URL parser reads from any spelling the URL Standard accepts", async () => {
    for (const [url, scope] of [
      ["http://\\evil.test/", "evil.test"],
      ["http:\\\\evil.test/", "evil.test"],
      ["http:/evil.test/", "evil.test"],
      ["http:evil.test/", "evil.test"],
      [" http://evil.test/", "evil.test"],
      ["http://ex\u00e4mple.test\\path", "xn--exmple-cua.test"],
      [`http://EXAMPLE.test/${"\u20ac".repeat(2000)}?q#f`, "example.test"],
      ["http://ex%41mple.test:8080/a", "example.test:8080"],
    ]) {
      let caught;
      try {
        await fetch(url);
      } catch (e) {
        caught = e;
      }
      expect(caught instanceof PermissionDenied).toBe(true);
      expect(caught.scope).toBe(scope);
    }
  });

  test("PermissionDenied is an Error and never names the request path", async () => {
    let caught;
    try {
      await fetch("http://example.com/private?token=abc");
    } catch (e) {
      caught = e;
    }
    expect(caught instanceof PermissionDenied).toBe(true);
    expect(caught instanceof Error).toBe(true);
    expect(caught.name).toBe("PermissionDenied");
    expect(caught.message).not.toContain("private");
    expect(caught.message).not.toContain("token");
  });

  test("rejects with the realm's PermissionDenied whatever the global binding holds", async () => {
    const Original = PermissionDenied;
    let called = 0;
    globalThis.PermissionDenied = class Fake {
      constructor(message) {
        called++;
        this.message = message;
      }
    };
    let caught;
    try {
      await fetch("http://example.com/");
    } catch (e) {
      caught = e;
    } finally {
      globalThis.PermissionDenied = Original;
    }
    expect(called).toBe(0);
    expect(caught instanceof Original).toBe(true);
    expect(caught.message).toBe("net: example.com");
    expect(caught.capability).toBe("net");
  });

  test("rejects with PermissionDenied after the global binding is deleted", async () => {
    const Original = PermissionDenied;
    delete globalThis.PermissionDenied;
    let caught;
    try {
      await fetch("http://example.com/");
    } catch (e) {
      caught = e;
    } finally {
      globalThis.PermissionDenied = Original;
    }
    expect(caught instanceof Original).toBe(true);
    expect(caught.name).toBe("PermissionDenied");
  });
});
