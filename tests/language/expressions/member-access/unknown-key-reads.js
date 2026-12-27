/*---
description: A read of a key no object holds answers as before, and an object that gets the key later is found by the next read
features: [Proxy, Reflect, TypedArray, optional-chaining, destructuring]
---*/

// A read whose key is a string no object holds answers that the property is missing without keeping the key
// (#3634). Each key here is made at run time, so no object holds its text until a test gives it one; a key made twice
// is two strings with the same text. Objects that see a key by its text (a proxy's traps, an index of an array,
// string or typed array) still get it, and a read after a definition finds the property: nothing remembers a miss.

let made = 0;
const fresh = (tag) => ["unheld", tag, made++, "key"].join("-");
const same = (text) => text.split("").join("");

describe("a read of a key no object holds", () => {
  test("every read of an ordinary object answers missing", () => {
    const o = { a: 1 };
    const k = fresh("plain");
    expect(o[k]).toBe(undefined);
    expect(o?.[k]).toBe(undefined);
    expect(k in o).toBe(false);
    expect(o.hasOwnProperty(k)).toBe(false);
    expect(Object.hasOwn(o, k)).toBe(false);
    expect(o.propertyIsEnumerable(k)).toBe(false);
    expect(Reflect.get(o, k)).toBe(undefined);
    expect(Reflect.has(o, k)).toBe(false);
    expect(Reflect.getOwnPropertyDescriptor(o, k)).toBe(undefined);
    expect(Object.getOwnPropertyDescriptor(o, k)).toBe(undefined);
    expect(delete o[k]).toBe(true);
    expect(Reflect.deleteProperty(o, k)).toBe(true);
    const { [k]: v = "default" } = o;
    expect(v).toBe("default");
    expect(Object.keys(o)).toEqual(["a"]);
  });

  test("a key defined after a miss is found by the next read", () => {
    const o = {};
    const k = fresh("later");
    expect(o[k]).toBe(undefined);
    expect(k in o).toBe(false);
    o[same(k)] = 5;
    expect(o[k]).toBe(5);
    expect(k in o).toBe(true);
    expect(Object.hasOwn(o, same(k))).toBe(true);
    expect(Reflect.getOwnPropertyDescriptor(o, same(k)).value).toBe(5);
    expect(delete o[same(k)]).toBe(true);
    expect(o[k]).toBe(undefined);
  });

  test("a key defined on a prototype after a miss is found, a getter running with the receiver", () => {
    const proto = {};
    const o = Object.create(proto);
    const k = fresh("proto");
    expect(o[k]).toBe(undefined);
    Object.defineProperty(proto, same(k), {
      get() {
        return this === o ? "receiver" : "other";
      },
    });
    expect(o[k]).toBe("receiver");
    expect(k in o).toBe(true);
    expect(o.hasOwnProperty(k)).toBe(false);
  });

  test("a key an object already holds is found through another string of its text", () => {
    const k = fresh("held");
    const o = { [k]: "held" };
    expect(o[same(k)]).toBe("held");
    expect(Object.hasOwn(o, same(k))).toBe(true);
  });

  test("a proxy's traps get the key's text", () => {
    const seen = [];
    const p = new Proxy({}, {
      get(t, key) { seen.push("get " + key); return "got " + key; },
      has(t, key) { seen.push("has " + key); return true; },
      getOwnPropertyDescriptor(t, key) { seen.push("gopd " + key); return undefined; },
      deleteProperty(t, key) { seen.push("delete " + key); return true; },
    });
    const k = fresh("proxy");
    expect(p[k]).toBe("got " + k);
    expect(k in p).toBe(true);
    expect(Object.hasOwn(p, k)).toBe(false);
    expect(Reflect.get(p, k)).toBe("got " + k);
    expect(delete p[k]).toBe(true);
    expect(seen).toEqual(["get " + k, "has " + k, "gopd " + k, "get " + k, "delete " + k]);
  });

  test("a proxy up the prototype chain gets the key's text", () => {
    const seen = [];
    const p = new Proxy({}, {
      get(t, key, receiver) { seen.push(key); return receiver === o ? "from proxy" : "other"; },
      has(t, key) { seen.push("has " + key); return false; },
    });
    const o = Object.create(p);
    const k = fresh("proxy-proto");
    expect(o[k]).toBe("from proxy");
    expect(k in o).toBe(false);
    expect(seen).toEqual([k, "has " + k]);
  });

  test("an index made at run time reaches an array, a string and a typed array", () => {
    // past the small integers whose texts are atoms already: elements are held without their key's atom
    const index = ["4", "3", "2", "1"].join("");
    const a = Array.from({ length: 5000 }, (_, i) => i * 2);
    expect(a[index]).toBe(8642);
    expect(index in a).toBe(true);
    expect(Object.hasOwn(a, index)).toBe(true);
    const text = "x".repeat(4321) + "y" + "x".repeat(10);
    expect(text[index]).toBe("y");
    expect(Object.hasOwn(text, index)).toBe(true);
    expect(new String(text)[index]).toBe("y");
    const big = new Uint8Array(5000);
    big[4321] = 42;
    expect(big[index]).toBe(42);
    expect(index in big).toBe(true);
    expect(Reflect.getOwnPropertyDescriptor(big, index).value).toBe(42);
    const ta = new Uint8Array([7, 8, 9]);
    expect([10, 20][fresh("array")]).toBe(undefined);
    expect("abc"[fresh("string")]).toBe(undefined);
    expect(ta[fresh("typed")]).toBe(undefined);
  });

  test("a typed array's canonical numeric keys made at run time are missing, and not inherited", () => {
    const ta = new Uint8Array([7, 8, 9]);
    const proto = Object.getPrototypeOf(Uint8Array.prototype);
    // a fraction and a negative integer whose texts no source names, and an index past the end
    const fraction = String(1 + (made + 1) / 1024);
    const negative = String(-4321 - made);
    const past = ["9", "8", "7", "6"].join("");
    proto[same(fraction)] = "inherited";
    proto[same(negative)] = "inherited";
    proto[same(past)] = "inherited";
    try {
      for (const k of [fraction, negative, past, same("-0")]) {
        expect(ta[k]).toBe(undefined);
        expect(k in ta).toBe(false);
        expect(Reflect.has(ta, k)).toBe(false);
      }
      expect(ta[Number(negative)]).toBe(undefined);
    } finally {
      delete proto[same(fraction)];
      delete proto[same(negative)];
      delete proto[same(past)];
    }
  });

  test("a key from an object's toString is read once converted", () => {
    const o = { a: 1 };
    let calls = 0;
    const text = fresh("converted");
    const key = { toString() { calls++; return text; } };
    expect(o[key]).toBe(undefined);
    expect(key in o).toBe(false);
    expect(Object.hasOwn(o, key)).toBe(false);
    expect(calls).toBe(3);
  });

  test("a number key with no atom reads as its text", () => {
    const o = {};
    const n = 1.25 + made / 1e6;
    expect(o[n]).toBe(undefined);
    o[String(n)] = "number";
    expect(o[n]).toBe("number");
    // a negative integer is no index: missing until a key of its text is defined
    const m = -98765 - made;
    expect(o[m]).toBe(undefined);
    expect(m in o).toBe(false);
    expect(Object.hasOwn(o, m)).toBe(false);
    o[String(m)] = "negative";
    expect(o[m]).toBe("negative");
    expect(m in o).toBe(true);
  });

  test("destructuring with a rest element leaves out a key no object holds, and one it holds", () => {
    const k = fresh("rest");
    const { [k]: v, ...rest } = { a: 1, b: 2 };
    expect(v).toBe(undefined);
    expect(rest).toEqual({ a: 1, b: 2 });
    const held = fresh("rest-held");
    const { [same(held)]: w, ...others } = { [held]: 3, c: 4 };
    expect(w).toBe(3);
    expect(others).toEqual({ c: 4 });
  });

  test("undefined and null still throw before anything is read", () => {
    const k = fresh("nullish");
    expect(() => undefined[k]).toThrow(TypeError);
    expect(() => null[k]).toThrow(TypeError);
    expect(() => Object.hasOwn(null, k)).toThrow(TypeError);
    expect(() => Object.getOwnPropertyDescriptor(undefined, k)).toThrow(TypeError);
    expect(() => Object.prototype.propertyIsEnumerable.call(null, k)).toThrow(TypeError);
    expect(() => Object.prototype.hasOwnProperty.call(undefined, k)).toThrow(TypeError);
  });

  test("reads in a hot loop answer the same", () => {
    const o = { a: 1 };
    const p = new Proxy({}, { get: (t, key) => key });
    let misses = 0, hits = 0;
    for (const i of Array.from({ length: 300 }, (_, j) => j)) {
      const k = fresh("loop");
      if (o[k] === undefined && !(k in o)) misses++;
      if (p[k] === k) hits++;
      if (i === 150) o[same(k)] = i;
      if (o[same(k)] === i) hits++;
    }
    expect(misses).toBe(300);
    expect(hits).toBe(301);
  });
});
