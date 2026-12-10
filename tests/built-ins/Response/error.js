/*---
description: Response.error makes a network error response
features: [fetch]
---*/

describe("Response.error", () => {
  test("is an enumerable, writable, configurable static method", () => {
    const desc = Object.getOwnPropertyDescriptor(Response, "error");
    expect(typeof desc.value).toBe("function");
    expect(desc.enumerable).toBe(true);
    expect(desc.writable).toBe(true);
    expect(desc.configurable).toBe(true);
    expect(desc.value.name).toBe("error");
    expect(desc.value.length).toBe(0);
  });

  test("has type error, status 0 and an empty statusText", () => {
    const r = Response.error();
    expect(r.type).toBe("error");
    expect(r.status).toBe(0);
    expect(r.statusText).toBe("");
  });
});
