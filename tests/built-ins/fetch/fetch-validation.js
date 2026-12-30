/*---
description: fetch argument validation and method restrictions
features: [fetch]
---*/

// a rejection with the error the check itself raises: its constructor and its message, on the same promise
const rejectsWith = async (promise, ErrorType, message) => {
  await expect(promise).rejects.toThrow(ErrorType);
  await expect(promise).rejects.toThrow(message);
};

describe("fetch", () => {
  test("is a writable, enumerable, configurable property of the global object before and after first use, a function named fetch with length 1 and native source", () => {
    // Check before reading globalThis.fetch so the deferred placeholder's own enumerability is tested first
    expect(Object.keys(globalThis).includes("fetch")).toBe(true);
    const descriptor = Object.getOwnPropertyDescriptor(globalThis, "fetch");
    expect(descriptor.value).toBe(fetch);
    expect(descriptor.writable).toBe(true);
    expect(descriptor.enumerable).toBe(true);
    expect(descriptor.configurable).toBe(true);
    expect(Object.keys(globalThis).includes("fetch")).toBe(true);
    expect(fetch.name).toBe("fetch");
    expect(fetch.length).toBe(1);
    expect(Function.prototype.toString.call(fetch)).toBe("function fetch() { [native code] }");
  });

  test("is a function", () => {
    expect(typeof fetch).toBe("function");
  });

  test("rejects with TypeError when called with no arguments", async () => {
    await rejectsWith(fetch(), TypeError, /1 argument required, but only 0 present/);
  });

  test("accepts POST method case-insensitively and with all supported body forms", async () => {
    const sentinel = new Error("pre-aborted");
    const controller = new AbortController();
    controller.abort(sentinel);
    const backing = new Uint8Array([10, 20, 30, 40, 50]);
    for (const init of [
      { method: "POST" },
      { method: "post", body: "hello" },
      { method: "POST", body: "" },
      { method: "POST", body: null },
      { method: "POST", body: undefined },
      { method: "POST", body: new Uint8Array([1, 2, 3]) },
      { method: "POST", body: new Uint8Array(backing.buffer, 1, 3) },
      { method: "POST", body: new DataView(backing.buffer, 2, 2) },
      { method: "POST", body: new ArrayBuffer(4) },
      { method: "POST", body: new Blob(["hi"], { type: "text/plain" }) },
      { method: "POST", body: new Blob(["hi"]) },
      { method: "POST", body: new URLSearchParams({ a: "1" }) },
    ]) {
      // Validation and body extraction run before the pre-aborted signal check:
      // rejecting with the exact sentinel proves none of these forms threw a TypeError.
      await expect(fetch("http://0.0.0.0:1/", { ...init, signal: controller.signal })).rejects.toBe(sentinel);
    }
  });

  test("accepts PUT, PATCH and DELETE with and without a body", async () => {
    const sentinel = new Error("pre-aborted");
    const controller = new AbortController();
    controller.abort(sentinel);
    for (const method of ["PUT", "put", "PATCH", "DELETE", "delete"]) {
      for (const init of [{ method }, { method, body: null }, { method, body: "" }, { method, body: "hello" }]) {
        await expect(fetch("http://0.0.0.0:1/", { ...init, signal: controller.signal })).rejects.toBe(sentinel);
      }
    }
  });

  // WHATWG Fetch, normalize a method: PATCH is the one method here whose lower-case spelling is another method
  test("rejects with TypeError for a PATCH that is not in upper case", async () => {
    await rejectsWith(fetch("http://example.com", { method: "patch" }), TypeError, /does not support method 'patch'/);
    await rejectsWith(fetch("http://example.com", { method: "Patch" }), TypeError, /does not support method 'Patch'/);
  });

  // U+017F, the long s, is S in upper case; a method's case changes for ASCII letters only
  test("rejects with TypeError for a method that is POST only in Unicode's upper case", async () => {
    // U+017F, whose upper case is S, is beyond U+00FF, so the ByteString conversion refuses it first
    await rejectsWith(fetch("http://example.com", { method: "po\u017Ft" }), TypeError, /greater than 255/);
    await rejectsWith(fetch("http://example.com", { method: "po\u00DFt" }), TypeError, /does not support method 'po\u00DFt'/);
  });

  test("rejects with TypeError for OPTIONS method", async () => {
    await rejectsWith(fetch("http://example.com", { method: "OPTIONS" }), TypeError, /does not support method 'OPTIONS'/);
  });

  test("rejects with TypeError when GET or HEAD carries a body", async () => {
    await rejectsWith(fetch("http://example.com", { body: "x" }), TypeError, /cannot have a body/);
    await rejectsWith(fetch("http://example.com", { method: "GET", body: "" }), TypeError, /cannot have a body/);
    await rejectsWith(fetch("http://example.com", { method: "HEAD", body: "x" }), TypeError, /cannot have a body/);
    await rejectsWith(fetch("http://example.com", { method: "HEAD", body: new Uint8Array(0) }), TypeError, /cannot have a body/);
  });

  test("accepts null and undefined body on GET and HEAD", async () => {
    const sentinel = new Error("pre-aborted");
    const controller = new AbortController();
    controller.abort(sentinel);
    for (const init of [
      { method: "GET", body: null },
      { method: "GET", body: undefined },
      { method: "HEAD", body: null },
      { method: "HEAD", body: undefined },
    ]) {
      await expect(fetch("http://0.0.0.0:1/", { ...init, signal: controller.signal })).rejects.toBe(sentinel);
    }
  });

  test("rejects with TypeError when body conversion throws", async () => {
    await rejectsWith(fetch("http://0.0.0.0:1/", { method: "POST", body: Symbol("x") }), TypeError, /Symbol/);
    const sentinel = new RangeError("body toString failed");
    await expect(
      fetch("http://0.0.0.0:1/", { method: "POST", body: { toString() { throw sentinel; } } }),
    ).rejects.toBe(sentinel);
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
    await rejectsWith(fetch("http://0.0.0.0:1/", { headers: [["X-One"]] }), TypeError, /construct 'Headers': Invalid value/);
    await rejectsWith(fetch("http://0.0.0.0:1/", { headers: [["X-One", "1", "2"]] }), TypeError, /construct 'Headers': Invalid value/);
  });

  test("rejects with TypeError for an invalid header name in a record", async () => {
    await rejectsWith(fetch("http://0.0.0.0:1/", { headers: { "bad name": "1" } }), TypeError, /Invalid name/);
  });

  test("rejects with TypeError for an invalid header name in a pair", async () => {
    await rejectsWith(fetch("http://0.0.0.0:1/", { headers: [["bad name", "1"]] }), TypeError, /Invalid name/);
  });

  test("rejects with TypeError for headers that are neither a sequence nor a record", async () => {
    await rejectsWith(fetch("http://0.0.0.0:1/", { headers: "X-One: 1" }), TypeError, /is not of type/);
  });

  test("rejects with TypeError for null headers", async () => {
    await rejectsWith(fetch("http://0.0.0.0:1/", { headers: null }), TypeError, /is not of type/);
  });

  test("rejects with TypeError for a header value above U+00FF", async () => {
    await rejectsWith(fetch("http://0.0.0.0:1/", { headers: { "X-One": "\u0100" } }), TypeError, /greater than 255/);
  });

  test("rejects with TypeError for a Symbol header value", async () => {
    await rejectsWith(fetch("http://0.0.0.0:1/", { headers: [["X-One", Symbol("v")]] }), TypeError, /a Symbol cannot be converted to a ByteString/);
  });

  test("rejects with TypeError for a header value with a line break", async () => {
    await rejectsWith(fetch("http://0.0.0.0:1/", { headers: { "X-One": "a\nb" } }), TypeError, /Headers': Invalid value/);
  });

  test("rejects with TypeError for a pair that is a string, not a sequence", async () => {
    await rejectsWith(fetch("http://0.0.0.0:1/", { headers: ["ab"] }), TypeError, /a header pair is not a sequence/);
  });

  test("rejects with TypeError for an @@iterator that is not callable", async () => {
    // non-enumerable, so a record conversion would accept the object: only the iterator rule refuses it
    const init = { "X-One": "1" };
    Object.defineProperty(init, Symbol.iterator, { value: 1, enumerable: false });
    await rejectsWith(fetch("http://0.0.0.0:1/", { headers: init }), TypeError, /@@iterator is not callable/);
  });

  test("converts every value before it checks a name", async () => {
    const sentinel = new RangeError("read before the name check");
    const init = { "bad name": "1", get "X-Later"() { throw sentinel; } };
    await expect(fetch("http://0.0.0.0:1/", { headers: init })).rejects.toBe(sentinel);
  });

  test("rejects with the error a URL's conversion throws", async () => {
    const sentinel = new Error("the URL does not convert");
    let promise;
    expect(() => { promise = fetch({ toString() { throw sentinel; } }); }).not.toThrow();
    expect(promise instanceof Promise).toBe(true);
    let caught;
    try { await promise; } catch (error) { caught = error; }
    expect(caught).toBe(sentinel);
  });

  test("rejects with TypeError for a malformed URL", async () => {
    let promise;
    expect(() => { promise = fetch("http://[bad"); }).not.toThrow();
    await rejectsWith(promise, TypeError, /Invalid fetch URL/);
  });

  test("reads a record's own enumerable keys only", () => {
    const init = { "X-One": "1" };
    Object.defineProperty(init, "X-Hidden", { get() { throw new Error("read a non-enumerable key"); }, enumerable: false });
    const p = fetch("http://0.0.0.0:1/", { headers: init });
    p.catch(() => {});
    expect(typeof p.then).toBe("function");
  });

  // #2649: the call checks its headers before it returns, and the checks match no RegExp a script can see
  test("leaves the script's RegExp match state alone when it checks the headers", async () => {
    /(keep)/.exec("xkeepx");
    const accepted = fetch("http://0.0.0.0:1/", { headers: { "X-One": "a value" } });
    const refused = fetch("http://0.0.0.0:1/", { headers: { "X-One": "Ā" } });
    const seen = [RegExp.$1, RegExp.lastMatch, RegExp.input];
    accepted.catch(() => {});
    await rejectsWith(refused, TypeError, /greater than 255/);
    expect(seen).toEqual(["keep", "keep", "xkeepx"]);
  });
});

describe("fetch's string arguments convert as Web IDL does", () => {
  test("a Symbol input rejects with the conversion's TypeError", async () => {
    await rejectsWith(fetch(Symbol("u")), TypeError, "Cannot convert a Symbol value to a string");
    await rejectsWith(fetch(Object(Symbol("u"))), TypeError, /Symbol/);
  });

  test("a Symbol method rejects as a ByteString conversion, not as an unsupported method", async () => {
    await rejectsWith(fetch("data:,x", { method: Symbol("m") }), TypeError, /a Symbol cannot be converted to a ByteString/);
  });

  test("a method with a character beyond U+00FF rejects as a ByteString conversion", async () => {
    await rejectsWith(fetch("data:,x", { method: "G\u0100T" }), TypeError, /greater than 255/);
  });

  test("a Symbol redirect rejects with the conversion's TypeError, not as an unknown mode", async () => {
    await rejectsWith(fetch("data:,x", { redirect: Symbol("r") }), TypeError, "Cannot convert a Symbol value to a string");
  });

  test("an input object converts through its toString, once", async () => {
    let calls = 0;
    const r = await fetch({ toString() { calls++; return "data:,hi"; } });
    expect(calls).toBe(1);
    expect(await r.text()).toBe("hi");
  });
});
