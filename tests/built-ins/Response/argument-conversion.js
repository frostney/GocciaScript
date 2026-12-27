/*---
description: new Response, Response.json and Response.redirect convert their arguments and their init's members once each, in Web IDL's order
features: [Response]
---*/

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
// a Proxy over target that records each property read
const recordedProxy = (log, target) => new Proxy(target, {
  get(t, k, r) { if (typeof k === "string") log.push(k); return Reflect.get(t, k, r); },
});
// a value whose conversions record themselves in log
const recordedValue = (log, name, value) => ({
  valueOf() { log.push(`${name}.valueOf`); return value; },
  toString() { log.push(`${name}.toString`); return String(value); },
});
const throwing = (name) => ({
  valueOf() { throw new EvalError(name); },
  toString() { throw new EvalError(name); },
});

describe("new Response(body, init)", () => {
  test("reads headers, status and statusText in that order, each once", () => {
    const log = [];
    const r = new Response(null, recordedInit(log, { statusText: "Created", status: 201, headers: { a: "1" } }));
    expect(log).toEqual(["headers", "status", "statusText"]);
    expect([r.status, r.statusText, r.headers.get("a")]).toEqual([201, "Created", "1"]);
  });

  test("reads only its members through a Proxy, in order", () => {
    const log = [];
    new Response(null, recordedProxy(log, {}));
    expect(log).toEqual(["headers", "status", "statusText"]);
  });

  test("the first member to fail gives the error", () => {
    const first = new EvalError("headers"), second = new EvalError("status");
    expect(() => new Response(null, recordedInit([], { status: second, headers: first }))).toThrow(first);
    const log = [];
    expect(() => new Response(null, recordedInit(log, { statusText: new EvalError("t"), status: second }))).toThrow(second);
    expect(log).toEqual(["status"]);
  });

  test("converts the body before init", () => {
    const log = [];
    const r = new Response(recordedValue(log, "body", "text"), recordedInit(log, { status: 201 }));
    expect(log).toEqual(["body.toString", "status"]);
    expect(r.status).toBe(201);
    expect(() => new Response(throwing("body"), recordedInit([], { statusText: new RangeError("t") }))).toThrow(EvalError);
  });

  test("the status converts as an unsigned short: modulo 2^16, NaN and the infinities 0", () => {
    expect(new Response(null, { status: 65736 }).status).toBe(200);
    expect(new Response(null, { status: -65336 }).status).toBe(200);
    expect(new Response(null, { status: 200.9 }).status).toBe(200);
    expect(new Response(null, { status: "201" }).status).toBe(201);
    expect(() => new Response(null, { status: 199.9 })).toThrow(RangeError);
    expect(() => new Response(null, { status: NaN })).toThrow("The status provided (0) is outside the range [200, 599].");
    expect(() => new Response(null, { status: Infinity })).toThrow("The status provided (0) is outside the range [200, 599].");
    expect(() => new Response(null, { status: "abc" })).toThrow(RangeError);
  });

  test("a BigInt or a Symbol status is a TypeError", () => {
    expect(() => new Response(null, { status: 200n })).toThrow(TypeError);
    expect(() => new Response(null, { status: Symbol("s") })).toThrow(TypeError);
  });

  test("the status converts once, and the range error names the converted value", () => {
    const log = [];
    expect(() => new Response(null, { status: recordedValue(log, "status", 1000) }))
      .toThrow("The status provided (1000) is outside the range [200, 599].");
    expect(log).toEqual(["status.valueOf"]);
    const again = [];
    expect(new Response(null, { status: recordedValue(again, "status", 65737) }).status).toBe(201);
    expect(again).toEqual(["status.valueOf"]);
  });

  test("the status text converts once", () => {
    const log = [];
    expect(new Response(null, { statusText: recordedValue(log, "statusText", "OK") }).statusText).toBe("OK");
    expect(log).toEqual(["statusText.toString"]);
  });

  test("a headers member that fails to convert wins over a status out of range", () => {
    expect(() => new Response(null, { status: 1000, headers: [[Symbol("h"), "v"]] })).toThrow(TypeError);
  });

  test("a status out of range wins over a header the fill refuses", () => {
    expect(() => new Response(null, { status: 1000, headers: [["a"]] })).toThrow(RangeError);
    expect(() => new Response(null, { status: 1000, headers: [["bad name", "v"]] })).toThrow(RangeError);
    expect(() => new Response(null, { statusText: "a\nb", headers: [["bad name", "v"]] })).toThrow("Invalid statusText");
  });

  test("an init that is not an object or null is a TypeError", () => {
    expect(() => new Response(null, 5)).toThrow("The provided value is not of type 'ResponseInit'.");
    expect(new Response(null, null).status).toBe(200);
  });
});

describe("Response.json(data, init)", () => {
  test("requires its data", () => {
    expect(() => Response.json()).toThrow("Failed to execute 'json' on 'Response': 1 argument required, but only 0 present.");
    expect(() => Response.json(undefined)).toThrow("The data is not JSON serializable");
  });

  test("converts init before it serializes the data", () => {
    const log = [];
    const data = { toJSON() { log.push("toJSON"); return 1; } };
    Response.json(data, recordedInit(log, { status: 201 }));
    expect(log).toEqual(["status", "toJSON"]);
    const status = new EvalError("status");
    expect(() => Response.json({ toJSON() { throw new RangeError("data"); } }, recordedInit([], { status }))).toThrow(status);
  });

  test("a value it cannot serialize wins over a status out of range", () => {
    expect(() => Response.json(undefined, { status: 1000 })).toThrow(TypeError);
  });
});

describe("Response.redirect(url, status)", () => {
  test("requires its URL", () => {
    expect(() => Response.redirect()).toThrow("Failed to execute 'redirect' on 'Response': 1 argument required, but only 0 present.");
  });

  test("converts the URL, then the status, before it parses the URL", () => {
    const log = [];
    const r = Response.redirect(recordedValue(log, "url", "http://example.com/"), recordedValue(log, "status", 301));
    expect(log).toEqual(["url.toString", "status.valueOf"]);
    expect([r.status, r.headers.get("location")]).toEqual([301, "http://example.com/"]);
    expect(() => Response.redirect("nope", throwing("status"))).toThrow(EvalError);
    expect(() => Response.redirect(throwing("url"), throwing("status"))).toThrow("url");
  });

  test("an unparsable URL wins over a status that is no redirect", () => {
    expect(() => Response.redirect("nope", 200)).toThrow(TypeError);
  });

  test("the status converts as an unsigned short", () => {
    expect(Response.redirect("http://example.com/", 65838).status).toBe(302);
    expect(Response.redirect("http://example.com/", "301").status).toBe(301);
    expect(Response.redirect("http://example.com/", undefined).status).toBe(302);
    expect(() => Response.redirect("http://example.com/", 302n)).toThrow(TypeError);
    expect(() => Response.redirect("http://example.com/", 200)).toThrow(RangeError);
  });
});

describe("Response's buffer body", () => {
  test("converts as a BufferSource: a resizable buffer, or a view of one or of a SharedArrayBuffer, is a TypeError", () => {
    const resizable = new ArrayBuffer(1, { maxByteLength: 2 });
    expect(() => new Response(resizable)).toThrow("Failed to construct 'Response': The provided ArrayBuffer value must not be resizable.");
    expect(() => new Response(new DataView(resizable))).toThrow("must not be resizable");
    expect(() => new Response(new Uint8Array(new SharedArrayBuffer(1)))).toThrow("Failed to construct 'Response': The provided ArrayBufferView value must not be shared.");
  });

  test("a SharedArrayBuffer is no BufferSource, so it converts as a string", async () => {
    expect(await new Response(new SharedArrayBuffer(1)).text()).toBe("[object SharedArrayBuffer]");
  });

  test("a buffer detached before the body is taken gives an empty body", async () => {
    const before = new ArrayBuffer(4);
    before.transfer();
    expect(await new Response(before).text()).toBe("");
    // the init converts after the body, and its getter detaches the buffer the body converted to
    const later = new Uint8Array([65, 66]);
    const response = new Response(later, { get status() { later.buffer.transfer(); return 200; } });
    expect(await response.text()).toBe("");
  });
});
