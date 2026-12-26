/*---
description: fetch converts its input and every RequestInit member once each, in Web IDL's order, before any check, and rejects when one fails
features: [fetch]
---*/

const MEMBERS = ["body", "cache", "credentials", "duplex", "headers", "integrity", "keepalive", "method", "mode", "priority",
  "redirect", "referrer", "referrerPolicy", "signal", "window"];
const VALID = {
  body: "b", cache: "default", credentials: "same-origin", duplex: "half", headers: { a: "1" }, integrity: "",
  keepalive: false, method: "POST", mode: "cors", priority: "auto", redirect: "follow", referrer: "",
  referrerPolicy: "", signal: null, window: null,
};
// an init whose members are getters that record their reads in log and return the given values (a member given an
// Error throws it)
const recordedInit = (log, members) => {
  const init = {};
  for (const [name, value] of Object.entries(members)) {
    Object.defineProperty(init, name, {
      get() { log.push(name); if (value instanceof Error) throw value; return value; },
      enumerable: true,
    });
  }
  return init;
};
// fetch(...), which must return a promise rather than throw
const call = (...args) => {
  let promise;
  expect(() => { promise = fetch(...args); }).not.toThrow();
  return promise;
};

describe("fetch's argument conversion", () => {
  test("reads every RequestInit member once, in lexicographic order", async () => {
    const log = [];
    const response = await call("data:,x", recordedInit(log, VALID));
    expect(log).toEqual(MEMBERS);
    expect(await response.text()).toBe("x");
  });

  test("reads the members through a Proxy in the same order", async () => {
    const log = [];
    const init = new Proxy({}, { get(t, k, r) { if (typeof k === "string") log.push(k); return Reflect.get(t, k, r); } });
    await call("data:,x", init);
    expect(log).toEqual(MEMBERS);
  });

  test("a member that throws stops the reads, and the first of two that throw gives the rejection", async () => {
    for (const [i, member] of MEMBERS.entries()) {
      const log = [];
      const error = new EvalError(member);
      const later = i + 1 < MEMBERS.length ? { [MEMBERS[i + 1]]: new RangeError("later") } : {};
      await expect(call("data:,x", recordedInit(log, { ...VALID, [member]: error, ...later }))).rejects.toBe(error);
      expect(log).toEqual(MEMBERS.slice(0, i + 1));
    }
  });

  test("converts the input before the init", async () => {
    const log = [];
    const input = { toString() { log.push("input"); throw new EvalError("input"); } };
    await expect(call(input, recordedInit(log, { method: new RangeError("method") }))).rejects.toThrow(EvalError);
    expect(log).toEqual(["input"]);
  });

  test("converts the init before it parses the URL", async () => {
    const error = new EvalError("method");
    await expect(call("http://[bad", recordedInit([], { method: error }))).rejects.toBe(error);
    await expect(call("nope", 5)).rejects.toThrow("The provided value is not of type 'RequestInit'.");
  });

  test("no argument rejects with a TypeError, and never throws", async () => {
    await expect(call()).rejects.toThrow("Failed to execute 'fetch': 1 argument required, but only 0 present.");
  });

  test("a value outside an enumeration rejects with a TypeError", async () => {
    for (const [member, value, type] of [
      ["cache", "bogus", "RequestCache"], ["credentials", "bogus", "RequestCredentials"], ["duplex", "full", "RequestDuplex"],
      ["mode", "bogus", "RequestMode"], ["priority", "bogus", "RequestPriority"], ["redirect", "bogus", "RequestRedirect"],
      ["referrerPolicy", "bogus", "ReferrerPolicy"],
    ]) {
      await expect(call("data:,x", { [member]: value })).rejects.toThrow(`The provided value '${value}' is not a valid enum value of type ${type}.`);
    }
  });

  test("the members GocciaScript has no use for are converted, then left alone", async () => {
    const log = [];
    const response = await call("data:,x", {
      cache: { toString() { log.push("cache"); return "no-store"; } },
      integrity: { toString() { log.push("integrity"); return "sha256-x"; } },
      keepalive: 1, mode: "no-cors", priority: "high", referrer: "about:client", referrerPolicy: "no-referrer", window: null,
    });
    expect(log).toEqual(["cache", "integrity"]);
    expect(response.status).toBe(200);
    await expect(call("data:,x", { integrity: Symbol("i") })).rejects.toThrow(TypeError);
    await expect(call("data:,x", { referrer: Symbol("r") })).rejects.toThrow(TypeError);
  });

  test("runs the Request constructor's checks on the members it does not otherwise use", async () => {
    // WHATWG Fetch, new Request(input, init): a non-null window, a referrer that does not parse, the mode "navigate",
    // "only-if-cached" outside the mode "same-origin", and "no-cors" with a method that is not CORS-safelisted
    await expect(call("data:,x", { window: 5 })).rejects.toThrow("window member must be null");
    await expect(call("data:,x", { window: {} })).rejects.toThrow(TypeError);
    await expect(call("data:,x", { referrer: "http://[" })).rejects.toThrow("The referrer 'http://[' is not a valid URL.");
    await expect(call("data:,x", { referrer: "/relative" })).rejects.toThrow(TypeError);
    await expect(call("data:,x", { mode: "navigate" })).rejects.toThrow("mode member is set as 'navigate'");
    await expect(call("data:,x", { cache: "only-if-cached" })).rejects.toThrow("'only-if-cached' can be set only with 'same-origin' mode.");
    await expect(call("data:,x", { cache: "only-if-cached", mode: "cors" })).rejects.toThrow(TypeError);
    await expect(call("data:,x", { method: "PUT", mode: "no-cors" })).rejects.toThrow("'PUT' is unsupported in no-cors mode.");
    for (const init of [{ window: null }, { referrer: "" }, { referrer: "http://example.com/" },
      { cache: "only-if-cached", mode: "same-origin" }, { method: "POST", mode: "no-cors" }, { mode: "same-origin" }])
      expect((await call("data:,x", init)).status).toBe(200);
  });

  test("the Request constructor's checks run in its order, after every member converts", async () => {
    const log = [];
    const init = { get window() { log.push("window"); return 5; }, get mode() { log.push("mode"); return "navigate"; } };
    await expect(call("data:,x", init)).rejects.toThrow("window member must be null");
    expect(log).toEqual(["mode", "window"]);
    await expect(call("data:,x", { referrer: "http://[", mode: "navigate" })).rejects.toThrow("referrer");
    await expect(call("data:,x", { mode: "navigate", cache: "only-if-cached" })).rejects.toThrow("'navigate'");
    await expect(call("data:,x", { cache: "only-if-cached", method: "OPTIONS" })).rejects.toThrow("'only-if-cached'");
    await expect(call("data:,x", { mode: "no-cors", method: "PUT", body: "x", headers: [["a"]] })).rejects.toThrow("no-cors");
  });

  test("a URL that does not parse, or has credentials, is refused before the Request constructor's other checks", async () => {
    // WHATWG Fetch, new Request(input, init): the URL is parsed, and one with credentials refused, first
    await expect(call("http://[bad", { method: "OPTIONS" })).rejects.toThrow("Invalid fetch URL");
    await expect(call("http://[bad", { headers: [["a"]] })).rejects.toThrow("Invalid fetch URL");
    await expect(call("nope", { mode: "navigate" })).rejects.toThrow("Invalid fetch URL");
    await expect(call("http://u:p@example.com/", { body: "x" })).rejects.toThrow("userinfo is not allowed");
    // a member that fails to convert still comes first
    const error = new RangeError("body");
    await expect(call("http://[bad", { get body() { throw error; } })).rejects.toBe(error);
  });

  test("a Symbol.hasInstance on TypeError does not change which error a bad URL gives", async () => {
    let calls = 0;
    Object.defineProperty(TypeError, Symbol.hasInstance, {
      value: () => { calls++; throw new EvalError("hook"); },
      configurable: true,
    });
    const reasons = [];
    try {
      for (const [url, init] of [["http://[bad", { method: "OPTIONS" }], ["http://[bad", undefined], ["http://127.0.0.1 /", undefined]]) {
        try { await call(url, init); } catch (e) { reasons.push(Object.getPrototypeOf(e) === TypeError.prototype ? e.message : String(e)); }
      }
    } finally {
      delete TypeError[Symbol.hasInstance];
    }
    expect(calls).toBe(0);
    expect(reasons.length).toBe(3);
    for (const reason of reasons) expect(reason.startsWith("Invalid fetch URL")).toBe(true);
  });

  test("a buffer body converts as a BufferSource", async () => {
    const resizable = new ArrayBuffer(1, { maxByteLength: 2 });
    await expect(call("data:,x", { method: "POST", body: resizable })).rejects.toThrow("must not be resizable");
    await expect(call("data:,x", { method: "POST", body: new Uint8Array(resizable) })).rejects.toThrow("must not be resizable");
    await expect(call("data:,x", { method: "POST", body: new Uint8Array(new SharedArrayBuffer(1)) })).rejects.toThrow("must not be shared");
    // a detached buffer holds no bytes
    const detached = new ArrayBuffer(4);
    detached.transfer();
    expect((await call("data:,x", { method: "POST", body: detached })).status).toBe(200);
  });

  test("a signal that is not an AbortSignal rejects with a TypeError; null is none", async () => {
    await expect(call("data:,x", { signal: 5 })).rejects.toThrow("member signal is not of type 'AbortSignal'.");
    await expect(call("data:,x", { signal: {} })).rejects.toThrow(TypeError);
    expect((await call("data:,x", { signal: null })).status).toBe(200);
  });

  test("the body converts as the other members do, before the method is checked against it", async () => {
    const log = [];
    const body = { toString() { log.push("body.toString"); return "x"; } };
    await expect(call("data:,x", recordedInit(log, { body, method: "GET" }))).rejects.toThrow("cannot have a body");
    expect(log).toEqual(["body", "body.toString", "method"]);
  });

  test("a body converts to its string, which fetch takes", async () => {
    const log = [];
    const response = await call("data:,x", { method: "POST", body: { toString() { log.push("body"); return "text"; } } });
    expect(log).toEqual(["body"]);
    expect(response.status).toBe(200);
  });
});
