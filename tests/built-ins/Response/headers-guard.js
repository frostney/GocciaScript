/*---
description: A Response's headers carry WHATWG Fetch's guard
features: [fetch]
---*/

describe("Response headers guard", () => {
  test("a Response made by script ignores Set-Cookie and Set-Cookie2", () => {
    const r = new Response(null, { headers: [["Set-Cookie", "a=1"], ["X-A", "1"]] });
    r.headers.append("set-cookie", "b=2");
    r.headers.set("Set-Cookie2", "c=3");
    expect([...r.headers]).toEqual([["x-a", "1"]]);
    r.headers.append("x-b", "2");
    expect(r.headers.get("x-b")).toBe("2");
  });

  test("Response.error() headers are immutable", () => {
    const h = Response.error().headers;
    expect(() => h.append("x", "1")).toThrow(TypeError);
    expect(() => h.set("x", "1")).toThrow(TypeError);
    expect(() => h.delete("x")).toThrow(TypeError);
  });

  test("Response.redirect() headers are immutable", () => {
    const r = Response.redirect("https://example.com/");
    expect(() => r.headers.set("location", "https://example.org/")).toThrow(TypeError);
    expect(r.headers.get("location")).toBe("https://example.com/");
  });

  test("Response.json() headers take the response guard", () => {
    const r = Response.json({}, { headers: { "Set-Cookie": "a=1" } });
    expect(r.headers.has("set-cookie")).toBe(false);
    expect(r.headers.get("content-type")).toBe("application/json");
  });

  test("clone() keeps the guard", () => {
    expect(() => Response.error().clone().headers.append("x", "1")).toThrow(TypeError);
  });

  test("an invalid name is a TypeError before the guard is checked", () => {
    expect(() => new Response().headers.append("bad name", "1")).toThrow(TypeError);
  });
});
