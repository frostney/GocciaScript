/*---
description: Response.error makes a network error response
features: [fetch]
---*/

describe("Response.error", () => {
  test("has type error, status 0 and an empty statusText", () => {
    const r = Response.error();
    expect(r.type).toBe("error");
    expect(r.status).toBe(0);
    expect(r.statusText).toBe("");
  });
});
