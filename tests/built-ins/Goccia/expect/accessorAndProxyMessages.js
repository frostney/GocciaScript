/*---
description: A failure message prints a value without calling its getters or a Proxy's traps, so it reports the assertion
features: [Goccia]
---*/

// Vitest 4.1.10 reads every getter and trap while it prints a message, and a getter or trap that throws replaces the
// assertion's message with its error. Here an accessor prints as [Getter], [Setter] or [Getter/Setter], as
// console.log prints one, and a proxy as its target (#2834).
const messageOf = (f) => {
  try {
    f();
  } catch (e) {
    return e.message;
  }
  throw new Error("the assertion passed");
};

describe("a failure message runs none of the printed value's code", () => {
  test("an accessor prints as one, and is not called", () => {
    let calls = 0;
    const o = { get x() { calls++; return 1; }, set w(v) { calls++; } };
    expect(messageOf(() => expect(o).toBe(1))).toBe("Expected { x: [Getter], w: [Setter] } to be 1");
    expect(messageOf(() => expect([o]).toEqual({ inner: o }))).toBe(
      "Expected [ { x: [Getter], w: [Setter] } ] to equal { inner: { x: [Getter], w: [Setter] } }",
    );
    expect(calls).toBe(0);
  });

  test("a getter that throws does not replace the assertion's message", () => {
    expect(messageOf(() => expect({ get z() { throw new Error("boom"); } }).toBe(1))).toBe(
      "Expected { z: [Getter] } to be 1",
    );
  });

  test("a proxy prints as its target, and a revoked one as <Revoked Proxy>", () => {
    const keysThrow = new Proxy({ a: 1 }, { ownKeys() { throw new Error("ownKeys trap"); } });
    expect(messageOf(() => expect(keysThrow).toBe(1))).toBe("Expected { a: 1 } to be 1");
    const { proxy, revoke } = Proxy.revocable({}, {});
    revoke();
    expect(messageOf(() => expect(proxy).toBe(1))).toBe("Expected <Revoked Proxy> to be 1");
    expect(messageOf(() => expect({ p: proxy }).toBe(1))).toBe("Expected { p: <Revoked Proxy> } to be 1");
  });

  test("an error's accessor name, message and cause are not called", () => {
    const e = new Error("m");
    Object.defineProperty(e, "name", { get() { throw new Error("name"); } });
    Object.defineProperty(e, "message", { get() { throw new Error("message"); } });
    Object.defineProperty(e, "cause", { get() { throw new Error("cause"); } });
    expect(messageOf(() => expect(e).toBe(1))).toBe("Expected Error { [cause]: [Getter] } to be 1");
  });

  test("a web interface's prototype, whose getters refuse it, is printed and the assertion reported", () => {
    for (const p of [URL.prototype, URLSearchParams.prototype, DOMException.prototype, Blob.prototype,
      File.prototype, Response.prototype, TextEncoder.prototype, TextDecoder.prototype]) {
      expect(messageOf(() => expect({}).toBe(p))).toMatch(/^Expected \{\} to be \{ /);
    }
    expect(messageOf(() => expect({}).toBe(URL.prototype))).toBe(
      "Expected {} to be { href: [Getter/Setter], origin: [Getter], protocol: [Getter/Setter], " +
        "username: [Getter/Setter], password: [Getter/Setter], host: [Getter/Setter], hostname: [Getter/Setter], " +
        "port: [Getter/Setter], pathname: [Getter/Setter], search: [Getter/Setter], searchParams: [Getter], " +
        "hash: [Getter/Setter], toString: [Function toString], toJSON: [Function toJSON] }",
    );
  });

  test("no getter, setter or trap of an error, a Date, a function or a proxy runs", () => {
    const ran = [];
    const getter = (name) => ({ get() { ran.push(name); throw new Error(name); }, enumerable: true, configurable: true });
    const handler = {};
    for (const trap of ["get", "has", "ownKeys", "getOwnPropertyDescriptor", "getPrototypeOf", "apply"])
      handler[trap] = () => { ran.push(trap); throw new Error(trap); };
    const error = new Error("m", { cause: new Proxy({}, handler) });
    for (const k of ["name", "message", "stack"]) Object.defineProperty(error, k, getter("error." + k));
    const date = Object.defineProperty(new Date(0), "x", getter("date.x"));
    const fn = Object.defineProperty({ f() {} }.f, "name", getter("function.name"));
    const tagged = Object.setPrototypeOf({ g() {} }.g, Object.create(Function.prototype, {
      [Symbol.toStringTag]: getter("function prototype[Symbol.toStringTag]"),
    }));
    const values = [error, date, fn, tagged, new Proxy({ a: 1 }, handler), new Proxy([1, , 3], handler),
      new Proxy({ f() {} }.f, handler), new Map([[new Proxy({}, handler), error]]), new Set([date])];
    expect(() => expect(values).toBe(1)).toThrow();
    expect(() => expect(values).toEqual(1)).toThrow();
    expect(ran).toEqual([]);
  });

  test(".toBeInstanceOf() names the subject and the class without calling a getter or trap", () => {
    const ran = [];
    const trap = (name) => () => { ran.push(name); throw new Error(name); };
    class Plain {}
    class Sibling {}
    class Nameless {}
    Object.defineProperty(Nameless, "name", { get: trap("static name") });
    const ctorGetter = Object.defineProperty(new Plain(), "constructor", { get: trap("constructor") });
    const named = Object.defineProperties({}, { name: { get: trap("name") }, message: { get: trap("message") } });
    // no getPrototypeOf trap: instanceof itself would call it
    const proxied = new Proxy(new Plain(), { get: trap("get"), getOwnPropertyDescriptor: trap("descriptor"),
      ownKeys: trap("ownKeys"), has: trap("has") });
    const proxiedClass = new Proxy(Sibling, { getOwnPropertyDescriptor: trap("class descriptor") });
    expect(messageOf(() => expect(new Plain()).toBeInstanceOf(Nameless))).toBe(
      "Expected Plain{} to be an instance of [Function]",
    );
    expect(messageOf(() => expect(ctorGetter).toBeInstanceOf(Sibling))).toBe("Expected {} to be an instance of Sibling");
    expect(messageOf(() => expect(named).toBeInstanceOf(Sibling))).toBe("Expected {} to be an instance of Sibling");
    expect(messageOf(() => expect(proxied).toBeInstanceOf(Sibling))).toBe("Expected {} to be an instance of Sibling");
    expect(messageOf(() => expect(new Plain()).toBeInstanceOf(proxiedClass))).toBe(
      "Expected Plain{} to be an instance of Sibling",
    );
    expect(ran).toEqual([]);
  });
});
