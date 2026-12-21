/*---
description: Response.json makes a response of type default with its data serialized and the application/json content type
features: [fetch]
---*/

describe("Response.json", () => {
  test("is an enumerable, writable, configurable static method", () => {
    const desc = Object.getOwnPropertyDescriptor(Response, "json");
    expect(typeof desc.value).toBe("function");
    expect(desc.enumerable).toBe(true);
    expect(desc.writable).toBe(true);
    expect(desc.configurable).toBe(true);
    expect(desc.value.name).toBe("json");
    expect(desc.value.length).toBe(1);
  });

  test("sets application/json when init names no content type", async () => {
    const r = Response.json({ a: 1 }, { status: 201, headers: { "X-A": "1" } });
    expect(r.status).toBe(201);
    expect(r.headers.get("content-type")).toBe("application/json");
    expect(r.headers.get("x-a")).toBe("1");
    expect(await r.json()).toEqual({ a: 1 });
  });

  test("has type default", () => {
    expect(Response.json({}).type).toBe("default");
  });

  test("keeps a content type init names", () => {
    const r = Response.json({}, { headers: { "Content-Type": "application/ld+json" } });
    expect(r.headers.get("content-type")).toBe("application/ld+json");
  });

  test("reads init.headers once", () => {
    let reads = 0;
    const init = { get headers() { reads++; return { "X-A": "1" }; } };
    Response.json({}, init);
    expect(reads).toBe(1);
  });

  test("throws TypeError for a null body status", () => {
    expect(() => Response.json({}, { status: 204 })).toThrow(TypeError);
  });

  test("throws TypeError for data JSON cannot serialize", () => {
    expect(() => Response.json(undefined)).toThrow(TypeError);
  });
});
