/*---
description: A for(;;) head that starts with yield and a regular expression holding a ) is read as the loop it is
features: [generators, regexp]
---*/

describe("yield and a regular expression in a for(;;) head", () => {
  test("in a generator declared with function", () => {
    const log = [];
    function* g() { for (yield /[)]/; false;) {} log.push("after"); }
    const it = g();
    const first = it.next();
    it.next();
    expect(first.value.source).toBe("[)]");
    expect(log).toEqual(["after"]);
  });

  test("in a generator method", () => {
    const log = [];
    const o = { *g() { for (yield /[)]/; false;) {} log.push("after"); } };
    const it = o.g();
    it.next();
    it.next();
    expect(log).toEqual(["after"]);
  });
});
