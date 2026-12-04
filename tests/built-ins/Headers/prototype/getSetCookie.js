/*---
description: Headers.prototype.getSetCookie and how Set-Cookie headers are kept apart
features: [fetch]
---*/

describe("Headers.prototype.getSetCookie", () => {
  test("returns each Set-Cookie value, in order", () => {
    const h = new Headers();
    h.append("Set-Cookie", "z=1");
    h.append("set-cookie", "a=2; Path=/");
    expect(h.getSetCookie()).toEqual(["z=1", "a=2; Path=/"]);
  });

  test("get joins the values while iteration keeps each Set-Cookie pair", () => {
    const h = new Headers([["Set-Cookie", "a=1"], ["X-A", "1"], ["Set-Cookie", "b=2"], ["x-a", "2"]]);
    expect(h.get("set-cookie")).toBe("a=1, b=2");
    expect([...h]).toEqual([["set-cookie", "a=1"], ["set-cookie", "b=2"], ["x-a", "1, 2"]]);
  });

  test("set replaces every Set-Cookie value", () => {
    const h = new Headers([["Set-Cookie", "a=1"], ["Set-Cookie", "b=2"]]);
    h.set("Set-Cookie", "c=3");
    expect(h.getSetCookie()).toEqual(["c=3"]);
  });

  test("a Headers copied from another keeps its Set-Cookie values apart", () => {
    const h = new Headers([["Set-Cookie", "a=1"], ["Set-Cookie", "b=2"]]);
    expect(new Headers(h).getSetCookie()).toEqual(["a=1", "b=2"]);
  });
});
