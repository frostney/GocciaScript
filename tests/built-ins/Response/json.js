/*---
description: Response.json makes a response of type default
features: [fetch]
---*/

describe("Response.json", () => {
  test("has type default", () => {
    expect(Response.json({}).type).toBe("default");
  });
});
