/*---
description: Response constructor and property accessors
features: [fetch]
---*/

describe("Response constructor", () => {
  test("creates a Response instance", () => {
    const r = new Response();
    expect(r).toBeInstanceOf(Response);
  });

  test("has default status 200", () => {
    const r = new Response();
    expect(r.status).toBe(200);
  });

  test("ok is true for default status", () => {
    const r = new Response();
    expect(r.ok).toBe(true);
  });

  test("type is default", () => {
    const r = new Response();
    expect(r.type).toBe("default");
  });

  test("bodyUsed is initially false", () => {
    const r = new Response();
    expect(r.bodyUsed).toBe(false);
  });

  test("redirected is initially false", () => {
    const r = new Response();
    expect(r.redirected).toBe(false);
  });

  test("toString tag is Response", () => {
    const r = new Response();
    expect(Object.prototype.toString.call(r)).toBe("[object Response]");
  });

  test("accepts body as first argument", async () => {
    const r = new Response("hello");
    const text = await r.text();
    expect(text).toBe("hello");
  });

  test("accepts null body", async () => {
    const r = new Response(null);
    const text = await r.text();
    expect(text).toBe("");
  });

  test("accepts status in init", () => {
    const r = new Response(null, { status: 404 });
    expect(r.status).toBe(404);
    expect(r.ok).toBe(false);
  });

  test("accepts a statusText with a tab and obs-text", () => {
    expect(new Response(null, { statusText: "Caf\u00e9\tOK" }).statusText).toBe("Caf\u00e9\tOK");
  });

  test("throws TypeError for a statusText that is not a reason-phrase", () => {
    expect(() => new Response(null, { statusText: "a\nb" })).toThrow(TypeError);
    expect(() => new Response(null, { statusText: "a\rb" })).toThrow(TypeError);
  });

  test("throws TypeError for a statusText that is not a ByteString", () => {
    expect(() => new Response(null, { statusText: "\u0100" })).toThrow(TypeError);
  });

  test("leaves the script's RegExp match state alone", () => {
    /(keep)/.exec("keep");
    new Response(null, { statusText: "OK" });
    let refused = 0;
    try { new Response(null, { statusText: "a\nb" }); } catch (e) { refused = refused + 1; }
    const seen = [RegExp.$1, RegExp.lastMatch, refused];
    expect(seen).toEqual(["keep", "keep", 1]);
  });

  // #2649: a headers init runs Headers' name, value and ByteString checks
  test("leaves the script's RegExp match state alone when it checks its headers", () => {
    /(keep)/.exec("xkeepx");
    new Response("body", { headers: { "X-Custom": "value" } });
    let refused = 0;
    try { new Response(null, { headers: { "X-Custom": "Ā" } }); } catch (e) { refused = refused + 1; }
    const seen = [RegExp.$1, RegExp.lastMatch, RegExp.input, refused];
    expect(seen).toEqual(["keep", "keep", "xkeepx", 1]);
  });

  test("accepts statusText in init", () => {
    const r = new Response(null, { status: 404, statusText: "Not Found" });
    expect(r.statusText).toBe("Not Found");
  });

  test("accepts headers as plain object in init", () => {
    const r = new Response(null, {
      headers: { "X-Custom": "value" },
    });
    expect(r.headers.get("x-custom")).toBe("value");
  });

  test("accepts headers as Headers instance in init", () => {
    const h = new Headers({ "Content-Type": "text/plain" });
    const r = new Response(null, { headers: h });
    expect(r.headers.get("content-type")).toBe("text/plain");
  });

  test("response headers are independent from init headers", () => {
    const h = new Headers({ "X-Test": "original" });
    const r = new Response(null, { headers: h });
    expect(r.headers.get("x-test")).toBe("original");
    // response.headers should be a separate object
    expect(r.headers).not.toBe(h);
  });

  test("throws RangeError for status below 200", () => {
    expect(() => new Response(null, { status: 100 })).toThrow(RangeError);
  });

  test("throws RangeError for status above 599", () => {
    expect(() => new Response(null, { status: 600 })).toThrow(RangeError);
  });

  test("body and init together", async () => {
    const r = new Response("ok", { status: 201, statusText: "Created" });
    expect(r.status).toBe(201);
    expect(r.statusText).toBe("Created");
    const text = await r.text();
    expect(text).toBe("ok");
  });
});

describe("Response init non-finite status", () => {
  test("status Infinity throws RangeError", () => {
    expect(() => new Response(null, { status: Infinity })).toThrow(RangeError);
  });

  test("status NaN throws RangeError", () => {
    expect(() => new Response(null, { status: NaN })).toThrow(RangeError);
  });
});

describe("Response's operations, as Web IDL defines them", () => {
  test("Object.keys lists the static operations in the order they are defined", () => {
    expect(Object.keys(Response)).toEqual(["error", "json", "redirect"]);
  });

  test("constructor and its symbol-keyed members stay not enumerable", () => {
    expect(Response.prototype.propertyIsEnumerable("constructor")).toBe(false);
    expect(Response.prototype.propertyIsEnumerable(Symbol.toStringTag)).toBe(false);
  });
});

test("a Symbol body is a TypeError, a wrapped Symbol too", () => {
  expect(() => new Response(Symbol("b"))).toThrow(TypeError);
  expect(() => new Response(Object(Symbol("b")))).toThrow(TypeError);
});
