/*---
description: Headers.prototype.getSetCookie
features: [fetch]
---*/

describe("Headers.prototype.getSetCookie", () => {
  test("returns each Set-Cookie value, in order", () => {
    const h = new Headers();
    h.append("Set-Cookie", "z=1");
    h.append("set-cookie", "a=2; Path=/");
    expect(h.getSetCookie()).toEqual(["z=1", "a=2; Path=/"]);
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
