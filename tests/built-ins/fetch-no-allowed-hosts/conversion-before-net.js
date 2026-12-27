/*---
description: fetch converts and checks every argument before the net capability judges the request
features: [fetch]
---*/

describe("fetch without the net capability", () => {
  test("a member that fails to convert rejects with its own error, not PermissionDenied", async () => {
    const log = [];
    const error = new EvalError("method");
    const init = {
      get headers() { log.push("headers"); return { a: "1" }; },
      get method() { log.push("method"); throw error; },
    };
    await expect(fetch("http://example.com/", init)).rejects.toBe(error);
    expect(log).toEqual(["headers", "method"]);
  });

  test("every member is read before the capability refuses the request", async () => {
    const log = [];
    const init = new Proxy({}, { get(t, k, r) { if (typeof k === "string") log.push(k); return Reflect.get(t, k, r); } });
    await expect(fetch("http://example.com/", init)).rejects.toThrow(PermissionDenied);
    expect(log).toEqual(["body", "cache", "credentials", "duplex", "headers", "integrity", "keepalive", "method", "mode",
      "priority", "redirect", "referrer", "referrerPolicy", "signal", "window"]);
  });

  test("a value outside an enumeration and an unsupported method reject with a TypeError, not PermissionDenied", async () => {
    await expect(fetch("http://example.com/", { redirect: "bogus" })).rejects.toThrow(TypeError);
    await expect(fetch("http://example.com/", { method: "OPTIONS" })).rejects.toThrow("does not support method 'OPTIONS'");
    await expect(fetch("http://example.com/", { method: "GET", body: "x" })).rejects.toThrow("cannot have a body");
    await expect(fetch("http://example.com/", { headers: [["bad name", "v"]] })).rejects.toThrow("Invalid name");
  });

  test("an input that fails to convert rejects with its own error", async () => {
    const error = new EvalError("input");
    await expect(fetch({ toString() { throw error; } })).rejects.toBe(error);
  });
});
