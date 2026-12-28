/*---
description: Headers and fetch do not depend on what a script put on Object.prototype before their first use
features: [fetch]
---*/

test("Headers is built after a script extended Object.prototype", () => {
  Object.prototype.furtherRealm = true;
  try {
    expect(new Headers([["a", "b"]]).get("a")).toBe("b");
    expect(typeof fetch).toBe("function");
  } finally {
    delete Object.prototype.furtherRealm;
  }
});
