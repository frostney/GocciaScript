/*---
description: A proxy's own property lookup reports the trap's descriptor when the trap collects and makes a mapped arguments object
features: [arguments-object, compat-non-strict-mode, function-declarations, Goccia.gc, Proxy, Reflect]
---*/

// The trap runs a collection, which moves the proxy, and then makes a mapped arguments object. The paddings before
// the proxy and inside the trap vary, so that in some rounds the arguments object is allocated where the proxy was.
// A lookup that looked at its object again after the trap would take the arguments object for it and answer with
// the mapped parameter.
describe("a proxy's own property lookup across a collection in its trap", () => {
  const paddingsBefore = Array.from({ length: 12 }, (_, k) => k + 1);
  const paddingsInTrap = Array.from({ length: 4 }, (_, k) => k + 1);

  test.each([
    ["Object.getOwnPropertyDescriptor", (proxy) => Object.getOwnPropertyDescriptor(proxy, "0")],
    ["Reflect.getOwnPropertyDescriptor", (proxy) => Reflect.getOwnPropertyDescriptor(proxy, "0")],
  ])("%s reports the trap's value, not a mapped parameter", (_name, lookup) => {
    function mapped(parameter) {
      return arguments;
    }
    const target = { 0: "from the target" };
    let paddingInTrap = 0;
    let lastArguments = null;
    const handler = {
      getOwnPropertyDescriptor() {
        Goccia.gc();
        const padding = new Array(paddingInTrap);
        lastArguments = mapped("the mapped parameter");
        return {
          value: padding.length === paddingInTrap ? "from the trap" : "",
          writable: true,
          enumerable: true,
          configurable: true,
        };
      },
    };

    const values = new Set();
    for (const before of paddingsBefore) {
      for (const inTrap of paddingsInTrap) {
        paddingInTrap = inTrap;
        Goccia.gc();
        const padding = new Array(before);
        const proxy = new Proxy(target, handler);
        values.add(lookup(proxy).value);
        if (padding.length !== before) values.add("padding");
      }
    }

    expect([...values]).toEqual(["from the trap"]);
    expect(lastArguments[0]).toBe("the mapped parameter");
  });
});
