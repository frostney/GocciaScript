/*---
description: fetch argument validation and method restrictions
features: [fetch]
---*/

describe("fetch", () => {
  test("is a function", () => {
    expect(typeof fetch).toBe("function");
  });

  test("throws TypeError when called with no arguments", () => {
    expect(() => fetch()).toThrow(TypeError);
  });

  test("throws TypeError for POST method", () => {
    expect(() => fetch("http://example.com", { method: "POST" })).toThrow(TypeError);
  });

  test("throws TypeError for PUT method", () => {
    expect(() => fetch("http://example.com", { method: "PUT" })).toThrow(TypeError);
  });

  test("throws TypeError for DELETE method", () => {
    expect(() => fetch("http://example.com", { method: "DELETE" })).toThrow(TypeError);
  });

  test("throws TypeError for PATCH method", () => {
    expect(() => fetch("http://example.com", { method: "PATCH" })).toThrow(TypeError);
  });

  test("returns a thenable for GET", () => {
    const p = fetch("http://0.0.0.0:1/");
    p.catch(() => {});
    expect(typeof p.then).toBe("function");
    expect(typeof p.catch).toBe("function");
  });

  test("rejected promise for invalid host", async () => {
    let caught = false;
    await fetch("http://0.0.0.0:1/").catch((e) => {
      caught = true;
      expect(e.name).toBe("TypeError");
      expect(typeof e.message).toBe("string");
    });
    expect(caught).toBe(true);
  });

  test("rejected promise for unsupported scheme", async () => {
    let caught = false;
    await fetch("ftp://example.com").catch((e) => {
      caught = true;
      expect(e.name).toBe("TypeError");
    });
    expect(caught).toBe(true);
  });

  test("accepts URL object as first argument", () => {
    const url = new URL("http://0.0.0.0:1/");
    const p = fetch(url);
    p.catch(() => {});
    expect(typeof p.then).toBe("function");
  });

  test("accepts method option case-insensitively", () => {
    const p = fetch("http://0.0.0.0:1/", { method: "get" });
    p.catch(() => {});
    expect(typeof p.then).toBe("function");
  });

  test("accepts head method", () => {
    const p = fetch("http://0.0.0.0:1/", { method: "HEAD" });
    p.catch(() => {});
    expect(typeof p.then).toBe("function");
  });

  test("accepts headers as plain object", () => {
    const p = fetch("http://0.0.0.0:1/", {
      headers: { "X-Custom": "value" },
    });
    p.catch(() => {});
    expect(typeof p.then).toBe("function");
  });

  test("accepts headers as Headers instance", () => {
    const h = new Headers({ "X-Custom": "value" });
    const p = fetch("http://0.0.0.0:1/", { headers: h });
    p.catch(() => {});
    expect(typeof p.then).toBe("function");
  });
  test("throws TypeError for a header pair that is not two items", () => {
    expect(() => fetch("http://0.0.0.0:1/", { headers: [["X-One"]] })).toThrow(TypeError);
    expect(() => fetch("http://0.0.0.0:1/", { headers: [["X-One", "1", "2"]] })).toThrow(TypeError);
  });

  test("throws TypeError for an invalid header name in a record", () => {
    expect(() => fetch("http://0.0.0.0:1/", { headers: { "bad name": "1" } })).toThrow(TypeError);
  });

  test("throws TypeError for an invalid header name in a pair", () => {
    expect(() => fetch("http://0.0.0.0:1/", { headers: [["bad name", "1"]] })).toThrow(TypeError);
  });

  test("throws TypeError for headers that are neither a sequence nor a record", () => {
    expect(() => fetch("http://0.0.0.0:1/", { headers: "X-One: 1" })).toThrow(TypeError);
  });

  test("throws TypeError for null headers", () => {
    expect(() => fetch("http://0.0.0.0:1/", { headers: null })).toThrow(TypeError);
  });

  test("throws TypeError for a header value above U+00FF", () => {
    expect(() => fetch("http://0.0.0.0:1/", { headers: { "X-One": "\u0100" } })).toThrow(TypeError);
  });

  test("throws TypeError for a Symbol header value", () => {
    expect(() => fetch("http://0.0.0.0:1/", { headers: [["X-One", Symbol("v")]] })).toThrow(TypeError);
  });

  test("throws TypeError for a header value with a line break", () => {
    expect(() => fetch("http://0.0.0.0:1/", { headers: { "X-One": "a\nb" } })).toThrow(TypeError);
  });

  test("throws TypeError for a pair that is a string, not a sequence", () => {
    expect(() => fetch("http://0.0.0.0:1/", { headers: ["ab"] })).toThrow(TypeError);
  });

  test("throws TypeError for an @@iterator that is not callable", () => {
    // non-enumerable, so a record conversion would accept the object: only the iterator rule refuses it
    const init = { "X-One": "1" };
    Object.defineProperty(init, Symbol.iterator, { value: 1, enumerable: false });
    expect(() => fetch("http://0.0.0.0:1/", { headers: init })).toThrow(TypeError);
  });

  test("converts every value before it checks a name", () => {
    const init = { "bad name": "1", get "X-Later"() { throw new RangeError("read before the name check"); } };
    expect(() => fetch("http://0.0.0.0:1/", { headers: init })).toThrow(RangeError);
  });

  test("reads a record's own enumerable keys only", () => {
    const init = { "X-One": "1" };
    Object.defineProperty(init, "X-Hidden", { get() { throw new Error("read a non-enumerable key"); }, enumerable: false });
    const p = fetch("http://0.0.0.0:1/", { headers: init });
    p.catch(() => {});
    expect(typeof p.then).toBe("function");
  });
});
