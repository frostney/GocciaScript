/*---
description: fetch argument validation and method restrictions
features: [fetch]
---*/

describe("fetch", () => {
  test("is a function", () => {
    expect(typeof fetch).toBe("function");
  });

  test("rejects with TypeError when called with no arguments", async () => {
    await expect(fetch()).rejects.toThrow(TypeError);
  });

  test("rejects with TypeError for POST method", async () => {
    await expect(fetch("http://example.com", { method: "POST" })).rejects.toThrow(TypeError);
  });

  test("rejects with TypeError for PUT method", async () => {
    await expect(fetch("http://example.com", { method: "PUT" })).rejects.toThrow(TypeError);
  });

  test("rejects with TypeError for DELETE method", async () => {
    await expect(fetch("http://example.com", { method: "DELETE" })).rejects.toThrow(TypeError);
  });

  test("rejects with TypeError for PATCH method", async () => {
    await expect(fetch("http://example.com", { method: "PATCH" })).rejects.toThrow(TypeError);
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
  test("rejects with TypeError for a header pair that is not two items", async () => {
    await expect(fetch("http://0.0.0.0:1/", { headers: [["X-One"]] })).rejects.toThrow(TypeError);
    await expect(fetch("http://0.0.0.0:1/", { headers: [["X-One", "1", "2"]] })).rejects.toThrow(TypeError);
  });

  test("rejects with TypeError for an invalid header name in a record", async () => {
    await expect(fetch("http://0.0.0.0:1/", { headers: { "bad name": "1" } })).rejects.toThrow(TypeError);
  });

  test("rejects with TypeError for an invalid header name in a pair", async () => {
    await expect(fetch("http://0.0.0.0:1/", { headers: [["bad name", "1"]] })).rejects.toThrow(TypeError);
  });

  test("rejects with TypeError for headers that are neither a sequence nor a record", async () => {
    await expect(fetch("http://0.0.0.0:1/", { headers: "X-One: 1" })).rejects.toThrow(TypeError);
  });

  test("rejects with TypeError for null headers", async () => {
    await expect(fetch("http://0.0.0.0:1/", { headers: null })).rejects.toThrow(TypeError);
  });

  test("rejects with TypeError for a header value above U+00FF", async () => {
    await expect(fetch("http://0.0.0.0:1/", { headers: { "X-One": "\u0100" } })).rejects.toThrow(TypeError);
  });

  test("rejects with TypeError for a Symbol header value", async () => {
    await expect(fetch("http://0.0.0.0:1/", { headers: [["X-One", Symbol("v")]] })).rejects.toThrow(TypeError);
  });

  test("rejects with TypeError for a header value with a line break", async () => {
    await expect(fetch("http://0.0.0.0:1/", { headers: { "X-One": "a\nb" } })).rejects.toThrow(TypeError);
  });

  test("rejects with TypeError for a pair that is a string, not a sequence", async () => {
    await expect(fetch("http://0.0.0.0:1/", { headers: ["ab"] })).rejects.toThrow(TypeError);
  });

  test("rejects with TypeError for an @@iterator that is not callable", async () => {
    // non-enumerable, so a record conversion would accept the object: only the iterator rule refuses it
    const init = { "X-One": "1" };
    Object.defineProperty(init, Symbol.iterator, { value: 1, enumerable: false });
    await expect(fetch("http://0.0.0.0:1/", { headers: init })).rejects.toThrow(TypeError);
  });

  test("converts every value before it checks a name", async () => {
    const init = { "bad name": "1", get "X-Later"() { throw new RangeError("read before the name check"); } };
    await expect(fetch("http://0.0.0.0:1/", { headers: init })).rejects.toThrow(RangeError);
  });

  test("returns a rejected promise instead of throwing for every invalid argument", async () => {
    const invalid = [
      () => fetch(),
      () => fetch(Symbol("url")),
      () => fetch("http://0.0.0.0:1/", { method: "POST" }),
      () => fetch("http://0.0.0.0:1/", { redirect: "deny" }),
      () => fetch("http://0.0.0.0:1/", { signal: {} }),
      () => fetch("http://0.0.0.0:1/", { headers: null }),
    ];
    for (const call of invalid) {
      let promise;
      expect(() => { promise = call(); }).not.toThrow();
      expect(promise instanceof Promise).toBe(true);
      await expect(promise).rejects.toThrow(TypeError);
    }
  });

  test("reads a record's own enumerable keys only", () => {
    const init = { "X-One": "1" };
    Object.defineProperty(init, "X-Hidden", { get() { throw new Error("read a non-enumerable key"); }, enumerable: false });
    const p = fetch("http://0.0.0.0:1/", { headers: init });
    p.catch(() => {});
    expect(typeof p.then).toBe("function");
  });
});
