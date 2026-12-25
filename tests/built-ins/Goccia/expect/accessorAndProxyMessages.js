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

  test("a sample's proxied RegExp and Date print from their slots, and no replaced getter is handed the proxy's target", () => {
    const re = /a/g;
    const date = new Date(0);
    const handed = [];
    const source = Object.getOwnPropertyDescriptor(RegExp.prototype, "source");
    const toPrimitive = Object.getOwnPropertyDescriptor(Date.prototype, Symbol.toPrimitive);
    Object.defineProperty(RegExp.prototype, "source", {
      configurable: true,
      get() {
        handed.push(this);
        return "a";
      },
    });
    Object.defineProperty(Date.prototype, Symbol.toPrimitive, {
      configurable: true,
      value() {
        handed.push(this);
        return 0;
      },
    });
    try {
      try {
        expect(1).toEqual(expect.objectContaining({ r: new Proxy(re, {}), d: new Proxy(date, {}) }));
      } catch {}
    } finally {
      Object.defineProperty(RegExp.prototype, "source", source);
      Object.defineProperty(Date.prototype, Symbol.toPrimitive, toPrimitive);
    }
    expect(handed.includes(re) || handed.includes(date)).toBe(false);
  });

  test("a sample's error name, RegExp and typed array print without calling a toString or an own getter", () => {
    let calls = 0;
    const named = new Error("m");
    named.name = { toString: () => "CALL" + ++calls };
    const re = Object.defineProperty(/a/g, "source", { get: () => "SRC" + ++calls });
    const bytes = Object.defineProperty(new Uint8Array([1, 2]), "length", { get: () => ++calls });
    const text = messageOf(() => expect(1).toEqual(expect.arrayContaining([named, re, bytes])));
    expect(text).toContain("/a/g");
    expect(text).toContain("[1, 2]");
    expect(text).not.toContain("CALL");
    expect(text).not.toContain("SRC");
  });

  test("a matcher whose read throws on a passing call still counts as an assertion, as Vitest counts it", () => {
    expect.assertions(4);
    const throwing = {
      get x() {
        throw new Error("read");
      },
    };
    let thrown = 0;
    try {
      expect({ p: throwing }).toHaveProperty("p", throwing);
    } catch {
      thrown++;
    }
    try {
      expect([throwing]).toContain(throwing);
    } catch {
      thrown++;
    }
    try {
      expect({ a: throwing }).toMatchObject({ a: throwing });
    } catch {
      thrown++;
    }
    expect(thrown).toBe(3);
  });

  test("a passing call reads a primitive's wrapper tag and Object's name where Vitest's message reads them", () => {
    const ran = [];
    Object.defineProperty(Number.prototype, Symbol.toStringTag, {
      configurable: true,
      get() {
        ran.push("tag");
        return undefined;
      },
    });
    try {
      expect({ a: 1 }).toHaveProperty("a", 1);
    } finally {
      delete Number.prototype[Symbol.toStringTag];
    }
    const name = Object.getOwnPropertyDescriptor(Object, "name");
    Object.defineProperty(Object, "name", {
      configurable: true,
      get() {
        ran.push("Object.name");
        return "Object";
      },
    });
    try {
      expect({ a: 1, b: 2 }).not.toMatchObject({ a: 2 });
    } finally {
      Object.defineProperty(Object, "name", name);
    }
    expect(ran).toEqual(["tag", "Object.name"]);
  });

  test("an object tagged as a list prints an index getter in a sample as [Getter], read once as Vitest reads it", () => {
    const ran = [];
    const tagged = Object.defineProperty({ length: 1, [Symbol.toStringTag]: "Array" }, 0, {
      enumerable: true,
      get() {
        ran.push("get0");
        return "v";
      },
    });
    let message;
    try {
      expect(5).toBe(expect.arrayContaining([tagged]));
    } catch (e) {
      message = e.message;
    }
    expect(message).toContain("[Getter]");
    expect(ran).toEqual(["get0"]);
  });

  test("a passing call reads a key a script added to Object.prototype where Vitest's subset reads it", () => {
    const ran = [];
    Object.defineProperty(Object.prototype, "bar", {
      configurable: true,
      get() {
        ran.push("Object.prototype.bar");
        return undefined;
      },
    });
    try {
      expect({ foo: 1, bar: 2 }).not.toMatchObject({ foo: 2 });
    } finally {
      delete Object.prototype.bar;
    }
    expect(ran).toEqual(["Object.prototype.bar"]);
  });

  test("a passing call reads Function.prototype's name for a function without its own, as Vitest's message does", () => {
    const ran = [];
    const f = [() => 1][0];
    delete f.name;
    const name = Object.getOwnPropertyDescriptor(Function.prototype, "name");
    Object.defineProperty(Function.prototype, "name", {
      configurable: true,
      get() {
        ran.push("name");
        return "n";
      },
    });
    try {
      expect([f]).toContain(f);
    } finally {
      Object.defineProperty(Function.prototype, "name", name);
    }
    expect(ran).toEqual(["name", "name"]);
  });
});
