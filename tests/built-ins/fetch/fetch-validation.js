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
  test("is a function", () => {
    expect(typeof fetch).toBe("function");
  });

  test("rejects with TypeError when called with no arguments", async () => {
    await rejectsWith(fetch(), TypeError, /requires a URL argument/);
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

  test("rejects with TypeError for PUT method", async () => {
    await rejectsWith(fetch("http://example.com", { method: "PUT" }), TypeError, /does not support method 'PUT'/);
  });

  test("rejects with TypeError for DELETE method", async () => {
    await rejectsWith(fetch("http://example.com", { method: "DELETE" }), TypeError, /does not support method 'DELETE'/);
  });

  test("rejects with TypeError for PATCH method", async () => {
    await rejectsWith(fetch("http://example.com", { method: "PATCH" }), TypeError, /does not support method 'PATCH'/);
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

  test("answers a data: URL that has leading spaces, tabs and newlines", async () => {
    const response = await fetch(" \t\n\r data:text/plain,ok");
    expect(response.status).toBe(200);
    expect(await response.text()).toBe("ok");
  });

  test("answers a data: URL that has leading C0 controls and an upper-case scheme", async () => {
    const response = await fetch("\u0000\u001fDATA:text/plain,ok");
    expect(response.status).toBe(200);
    expect(await response.text()).toBe("ok");
  });

  test("answers a data: URL whose scheme has tabs and newlines inside it", async () => {
    const response = await fetch("d\ta\nt\ra:text/plain,ok#ignored");
    expect(response.status).toBe(200);
    expect(await response.text()).toBe("ok");
  });

  test("does not take a longer scheme that starts with data for a data: URL", async () => {
    await rejectsWith(fetch("database:text/plain,ok"), TypeError, /Invalid fetch URL/);
  });

  test("does not take the word data without a colon for a data: URL", async () => {
    await rejectsWith(fetch("data"), TypeError, /Invalid fetch URL/);
  });
});
