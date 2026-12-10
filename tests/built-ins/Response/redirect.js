/*---
description: Response.redirect makes a response of type default with the redirect status and a Location header
features: [fetch]
---*/

describe("Response.redirect", () => {
  test("is an enumerable, writable, configurable static method", () => {
    const desc = Object.getOwnPropertyDescriptor(Response, "redirect");
    expect(typeof desc.value).toBe("function");
    expect(desc.enumerable).toBe(true);
    expect(desc.writable).toBe(true);
    expect(desc.configurable).toBe(true);
    expect(desc.value.name).toBe("redirect");
    expect(desc.value.length).toBe(1);
  });

  test("has type default, the status and the Location header", () => {
    const r = Response.redirect("https://example.com/", 301);
    expect(r.type).toBe("default");
    expect(r.status).toBe(301);
    expect(r.headers.get("location")).toBe("https://example.com/");
  });
});
