/*---
description: A failure message prints a value without calling its getters or a Proxy's traps, and the matcher makes the reads Vitest 4.1.10's message makes
features: [Goccia]
---*/

// The text of a message runs none of the value's code: an accessor prints as [Getter], [Setter] or [Getter/Setter], as
// console.log prints one, and a proxy as its target (#2834, ADR 0331). Apart from the text, the matcher makes the reads
// Vitest 4.1.10's message makes, and a getter or trap that throws in one ends the assertion with its error, as in
// Vitest (#3263, ADR 0334). Each count and error below is Vitest 4.1.10's, measured.
const messageOf = (f) => {
  try {
    f();
  } catch (e) {
    return e.message;
  }
  throw new Error("the assertion passed");
};

describe("a failure message's text runs none of the printed value's code; the reads are Vitest's", () => {
  test("an accessor prints as one, and the matcher calls it as often as Vitest's message does", () => {
    let calls = 0;
    const o = { get x() { calls++; return 1; }, set w(v) { calls++; } };
    expect(messageOf(() => expect(o).toBe(1))).toBe("Expected { x: [Getter], w: [Setter] } to be 1");
    expect(calls).toBe(1);
    expect(messageOf(() => expect([o]).toEqual({ inner: o }))).toBe(
      "Expected [ { x: [Getter], w: [Setter] } ] to equal { inner: { x: [Getter], w: [Setter] } }",
    );
    expect(calls).toBe(3);
  });

  test("a getter or trap past the 40 characters Vitest's message reads is printed and not run", () => {
    let calls = 0;
    const { proxy, revoke } = Proxy.revocable({}, {});
    revoke();
    const o = { s: "x".repeat(50), t: 1, u: 2, o: { get g() { calls++; return 1; }, p: proxy } };
    const text = "{ s: 'xxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxx', t: 1, u: 2, o: { g: [Getter], p: <Revoked Proxy> } }";
    expect(messageOf(() => expect(o).toBe(1))).toBe("Expected " + text + " to be 1");
    expect(messageOf(() => expect(o).toBeNull())).toBe("Expected " + text + " to be null");
    expect(calls).toBe(0);
  });

  test("a getter that throws while Vitest's message reads it ends the assertion with its error", () => {
    expect(messageOf(() => expect({ get z() { throw new Error("boom"); } }).toBe(1))).toBe("boom");
  });

  test("a proxy prints as its target; a trap or revoked proxy Vitest's message reads ends the assertion", () => {
    const keysThrow = new Proxy({ a: 1 }, { ownKeys() { throw new Error("ownKeys trap"); } });
    expect(messageOf(() => expect(keysThrow).toBe(1))).toBe("ownKeys trap");
    const { proxy, revoke } = Proxy.revocable({}, {});
    revoke();
    expect(() => expect(proxy).toBe(1)).toThrow(TypeError);
    expect(() => expect({ p: proxy }).toBe(1)).toThrow(TypeError);
    expect(messageOf(() => expect(new Proxy({ a: 1 }, {})).toBe(1))).toBe("Expected { a: 1 } to be 1");
  });

  test("an error's accessor name and message are read as Vitest reads them, and printed without being called", () => {
    const ran = [];
    const e = new Error("m");
    Object.defineProperty(e, "name", { get() { ran.push("name"); return "N"; }, configurable: true });
    Object.defineProperty(e, "message", { get() { ran.push("message"); return "M"; } });
    Object.defineProperty(e, "cause", { get() { ran.push("cause"); return "C"; } });
    expect(messageOf(() => expect(e).toBe(1))).toBe("Expected Error { [cause]: [Getter] } to be 1");
    expect(ran).toEqual(["name", "message", "message"]);
    Object.defineProperty(e, "name", { get() { throw new Error("name"); } });
    expect(messageOf(() => expect(e).toBe(1))).toBe("name");
  });

  test("a web interface's prototype, whose getters refuse it, ends the assertion with the getter's TypeError", () => {
    for (const p of [URL.prototype, URLSearchParams.prototype, DOMException.prototype, Blob.prototype,
      File.prototype, Response.prototype, TextEncoder.prototype, TextDecoder.prototype]) {
      expect(() => expect({}).toBe(p)).toThrow(TypeError);
    }
  });

  test("the reads of an error, a Date, a function and a proxy are Vitest's", () => {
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
    expect(messageOf(() => expect(values).toBe(1))).toBe("error.name");
    expect(ran).toEqual(["error.name"]);
    expect(messageOf(() => expect(values).toEqual(1))).toBe("error.name");
    expect(ran).toEqual(["error.name", "error.name"]);
  });

  test(".toBeInstanceOf() reads the class's name and the subject as Vitest does", () => {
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
    expect(messageOf(() => expect(new Plain()).toBeInstanceOf(Nameless))).toBe("static name");
    expect(messageOf(() => expect(ctorGetter).toBeInstanceOf(Sibling))).toBe("constructor");
    expect(messageOf(() => expect(named).toBeInstanceOf(Sibling))).toBe("name");
    expect(messageOf(() => expect(proxied).toBeInstanceOf(Sibling))).toBe("get");
    expect(messageOf(() => expect(new Plain()).toBeInstanceOf(proxiedClass))).toBe(
      "Expected Plain{} to be an instance of Sibling",
    );
    expect(ran).toEqual(["static name", "constructor", "name", "get"]);
  });
});
