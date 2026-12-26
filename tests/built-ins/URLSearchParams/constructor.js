/*---
description: URLSearchParams constructor
features: [URLSearchParams]
---*/

describe("URLSearchParams constructor", () => {
  test("no arguments creates empty params", () => {
    const params = new URLSearchParams();
    expect(params.size).toBe(0);
  });

  test("string argument parses key=value pairs", () => {
    const params = new URLSearchParams("a=1&b=2");
    expect(params.get("a")).toBe("1");
    expect(params.get("b")).toBe("2");
    expect(params.size).toBe(2);
  });

  test("string with leading question mark strips it", () => {
    const params = new URLSearchParams("?a=1&b=2");
    expect(params.get("a")).toBe("1");
    expect(params.get("b")).toBe("2");
  });

  test("array of pairs initializes params", () => {
    const params = new URLSearchParams([["a", "1"], ["b", "2"]]);
    expect(params.get("a")).toBe("1");
    expect(params.get("b")).toBe("2");
  });

  test("array allows duplicate keys", () => {
    const params = new URLSearchParams([["a", "1"], ["a", "2"]]);
    expect(params.getAll("a")).toEqual(["1", "2"]);
  });

  test("object initializes params from own enumerable properties", () => {
    const params = new URLSearchParams({ a: "1", b: "2" });
    expect(params.get("a")).toBe("1");
    expect(params.get("b")).toBe("2");
  });

  test("copy from another URLSearchParams", () => {
    const source = new URLSearchParams("x=10&y=20");
    const copy = new URLSearchParams(source);
    expect(copy.get("x")).toBe("10");
    expect(copy.get("y")).toBe("20");
  });

  test("empty string creates empty params", () => {
    const params = new URLSearchParams("");
    expect(params.size).toBe(0);
  });

  test("string with encoded characters is decoded", () => {
    const params = new URLSearchParams("a=hello%20world");
    expect(params.get("a")).toBe("hello world");
  });

  test("plus sign in string is decoded as space", () => {
    const params = new URLSearchParams("a=hello+world");
    expect(params.get("a")).toBe("hello world");
  });

  test("malformed pair with fewer than 2 elements throws", () => {
    expect(() => {
      new URLSearchParams([["only-name"]]);
    }).toThrow(TypeError);
  });

  test("malformed pair with no elements throws", () => {
    expect(() => {
      new URLSearchParams([[]]);
    }).toThrow(TypeError);
  });

  test("malformed pair with more than 2 elements throws", () => {
    expect(() => {
      new URLSearchParams([["a", "1", "extra"]]);
    }).toThrow(TypeError);
  });

  test("numeric argument is coerced to string and parsed", () => {
    // URLSearchParams(123) coerces 123 to "123" then parses as form-encoded
    const params = new URLSearchParams(123);
    // "123" (no "=") parses as key "123" with empty value → "123="
    expect(params.toString()).toBe("123=");
  });

  test("explicit undefined init creates empty params", () => {
    const params = new URLSearchParams(undefined);
    expect(params.size).toBe(0);
    expect(params.toString()).toBe("");
  });

  test("names and values from an object or a sequence have lone surrogates replaced", () => {
    expect(new URLSearchParams({ "\ud800": "\udc00" }).get("�")).toBe("�");
    expect(new URLSearchParams([["\ud800", "\udc00"]]).get("�")).toBe("�");
  });

  test("object keys that become the same USVString are one entry holding the later value", () => {
    const params = new URLSearchParams({ "\ud800": "a", b: "x", "�": "c" });
    expect(params.size).toBe(2);
    expect(params.toString()).toBe("%EF%BF%BD=c&b=x");
  });

  test("sequence pairs that become the same USVString stay separate", () => {
    const params = new URLSearchParams([["\ud800", "a"], ["�", "b"]]);
    expect(params.size).toBe(2);
    expect(params.getAll("�")).toEqual(["a", "b"]);
  });

  test("string value preserves raw U+FFFE and U+FFFF", () => {
    const params = new URLSearchParams("a=\uFFFF&b=\uFFFE");
    expect(params.get("a")).toBe("\uFFFF");
    expect(params.get("b")).toBe("\uFFFE");
  });

  test("string value preserves percent-encoded U+FFFE and U+FFFF", () => {
    const params = new URLSearchParams("a=%EF%BF%BF&b=%EF%BF%BE");
    expect(params.get("a")).toBe("\uFFFF");
    expect(params.get("b")).toBe("\uFFFE");
  });

  test("string name preserves raw U+FFFE and U+FFFF", () => {
    const params = new URLSearchParams("\uFFFF=1&\uFFFE=2");
    expect([...params.keys()]).toEqual(["\uFFFF", "\uFFFE"]);
  });

  test("string name preserves percent-encoded U+FFFE and U+FFFF", () => {
    const params = new URLSearchParams("%EF%BF%BF=1&%EF%BF%BE=2");
    expect([...params.keys()]).toEqual(["\uFFFF", "\uFFFE"]);
  });

  test("object initializer preserves U+FFFE and U+FFFF", () => {
    const params = new URLSearchParams({ a: "\uFFFF", "\uFFFE": "1" });
    expect(params.get("a")).toBe("\uFFFF");
    expect(params.get("\uFFFE")).toBe("1");
  });

  test("string preserves other noncharacters and replacement character", () => {
    const params = new URLSearchParams(
      "a=%EF%BF%BD&b=%EF%B7%90&c=%F0%9F%BF%BE&d=%F4%8F%BF%BF"
    );
    expect(params.get("a")).toBe("\uFFFD");
    expect(params.get("b")).toBe("\uFDD0");
    expect(params.get("c")).toBe("\u{1FFFE}");
    expect(params.get("d")).toBe("\u{10FFFF}");
  });

  test("string replaces a truncated percent-encoded U+FFFF with U+FFFD", () => {
    const params = new URLSearchParams("a=%EF%BF");
    expect(params.get("a")).toBe("\uFFFD");
  });
});

describe("URLSearchParams's operations, as Web IDL defines them", () => {
  test("Object.keys lists the prototype's members in the order they are defined", () => {
    expect(Object.keys(URLSearchParams.prototype)).toEqual(["size", "append", "delete", "get", "getAll", "has", "set", "sort", "toString", "forEach", "keys", "values", "entries"]);
  });

  test("Object.keys lists the static operations in the order they are defined", () => {
    expect(Object.keys(URLSearchParams)).toEqual([]);
  });

  test("constructor and its symbol-keyed members stay not enumerable", () => {
    expect(URLSearchParams.prototype.propertyIsEnumerable("constructor")).toBe(false);
    expect(URLSearchParams.prototype.propertyIsEnumerable(Symbol.iterator)).toBe(false);
    expect(URLSearchParams.prototype.propertyIsEnumerable(Symbol.toStringTag)).toBe(false);
  });
});

describe("URLSearchParams constructor's argument conversion (Web IDL)", () => {
  test("a Symbol init is a TypeError; a wrapped Symbol is an object, so a record of no keys", () => {
    expect(() => new URLSearchParams(Symbol("a=1"))).toThrow(TypeError);
    expect(new URLSearchParams(Object(Symbol("a=1"))).toString()).toBe("");
  });

  test("a Symbol in a pair of a sequence is a TypeError", () => {
    expect(() => new URLSearchParams([[Symbol("k"), "v"]])).toThrow(TypeError);
    expect(() => new URLSearchParams([["k", Symbol("v")]])).toThrow(TypeError);
  });

  test("a Symbol key or value of a record is a TypeError", () => {
    expect(() => new URLSearchParams({ a: "1", [Symbol("k")]: "2" })).toThrow(TypeError);
    expect(() => new URLSearchParams({ a: Symbol("v") })).toThrow(TypeError);
  });

  test("a record's Symbol key that is not enumerable is skipped", () => {
    const o = { a: "1" };
    Object.defineProperty(o, Symbol("k"), { value: "2", enumerable: false });
    expect(new URLSearchParams(o).toString()).toBe("a=1");
  });

  test("a sequence converts whole before any pair's length is checked", () => {
    const log = [];
    const item = (s) => ({ toString() { log.push(s); return s; } });
    expect(() => new URLSearchParams([["a", "b", item("c")], [{ toString() { throw new RangeError("bad"); } }, "x"]])).toThrow(RangeError);
    expect(log).toEqual(["c"]);
    log.length = 0;
    expect(() => new URLSearchParams([["a", "b", item("c")], [item("d"), item("e")]])).toThrow(TypeError);
    expect(log).toEqual(["c", "d", "e"]);
  });

  test("the sequence's iterator method is read once", () => {
    let reads = 0;
    const init = { get [Symbol.iterator]() { reads++; return { *pairs() { yield ["a", "1"]; } }.pairs; } };
    expect(new URLSearchParams(init).toString()).toBe("a=1");
    expect(reads).toBe(1);
  });

  test("a URLSearchParams init is read through its iterator, as any sequence is", () => {
    const p = new URLSearchParams("a=1&b=2");
    const own = URLSearchParams.prototype[Symbol.iterator];
    let calls = 0;
    try {
      URLSearchParams.prototype[Symbol.iterator] = { entries() { calls++; return own.call(this); } }.entries;
      expect(new URLSearchParams(p).toString()).toBe("a=1&b=2");
    } finally {
      URLSearchParams.prototype[Symbol.iterator] = own;
    }
    expect(calls).toBe(1);
  });

  test("a pair that fails to convert ends the sequence without closing its iterator", () => {
    const log = [];
    const init = {
      [Symbol.iterator]() {
        let i = 0;
        return {
          next() { i++; return i === 1 ? { value: [Symbol("k"), "v"], done: false } : { value: undefined, done: true }; },
          return() { log.push("return"); return {}; },
        };
      },
    };
    expect(() => new URLSearchParams(init)).toThrow(TypeError);
    expect(log).toEqual([]);
  });

  test("an array init is read as its iterator reads it: a pair added while converting is read too", () => {
    const init = [["a", { toString() { init.push(["c", "d"]); return "b"; } }]];
    expect(new URLSearchParams(init).toString()).toBe("a=b&c=d");
  });

  test("an array init goes through the array iterator's next when a script replaces it", () => {
    const proto = Object.getPrototypeOf([][Symbol.iterator]());
    const own = proto.next;
    let calls = 0;
    let p;
    try {
      proto.next = { next() { calls++; return own.call(this); } }.next;
      p = new URLSearchParams([["a", "1"], ["b", "2"]]);
    } finally {
      proto.next = own;
    }
    expect(p.toString()).toBe("a=1&b=2");
    // the outer array's three steps and each pair's three
    expect(calls).toBe(9);
  });

  test("a URLSearchParams init goes through its iterator's next, and its pairs' array iteration, when a script replaces them", () => {
    const p = new URLSearchParams("a=1&b=2");
    const iterProto = Object.getPrototypeOf(p.entries());
    const ownNext = iterProto.next;
    let calls = 0;
    let q;
    try {
      iterProto.next = { next() { calls++; return ownNext.call(this); } }.next;
      q = new URLSearchParams(p);
    } finally {
      iterProto.next = ownNext;
    }
    expect(q.toString()).toBe("a=1&b=2");
    expect(calls).toBe(3);
    const arrayProto = Object.getPrototypeOf([][Symbol.iterator]());
    const ownArrayNext = arrayProto.next;
    calls = 0;
    try {
      arrayProto.next = { next() { calls++; return ownArrayNext.call(this); } }.next;
      q = new URLSearchParams(p);
    } finally {
      arrayProto.next = ownArrayNext;
    }
    expect(q.toString()).toBe("a=1&b=2");
    expect(calls).toBe(6);
  });

  test("a URLSearchParams init goes through Array.prototype's @@iterator for its pairs when a script replaces it", () => {
    const p = new URLSearchParams("a=1&b=2");
    const own = Array.prototype[Symbol.iterator];
    let calls = 0;
    let q;
    try {
      Array.prototype[Symbol.iterator] = { values() { calls++; return own.call(this); } }.values;
      q = new URLSearchParams(p);
    } finally {
      Array.prototype[Symbol.iterator] = own;
    }
    expect(q.toString()).toBe("a=1&b=2");
    expect(calls).toBe(2);
  });

  test("an array init with an @@iterator of its own goes through it", () => {
    const init = [["a", "1"]];
    init[Symbol.iterator] = { *pairs() { yield ["x", "y"]; } }.pairs;
    expect(new URLSearchParams(init).toString()).toBe("x=y");
  });

  test("an array iterator next made a getter is called, not a value Object.prototype gives", () => {
    const proto = Object.getPrototypeOf([][Symbol.iterator]());
    const own = Object.getOwnPropertyDescriptor(proto, "next");
    let p;
    try {
      Object.defineProperty(proto, "next", { get() { return () => ({ done: true }); }, configurable: true });
      Object.prototype.value = own.value;
      p = new URLSearchParams([["a", "1"]]);
    } finally {
      delete Object.prototype.value;
      Object.defineProperty(proto, "next", own);
    }
    expect(p.toString()).toBe("");
  });

  test("a URLSearchParams init's iterator next made a getter is called, not a value Object.prototype gives", () => {
    const p = new URLSearchParams("a=1");
    const proto = Object.getPrototypeOf(p.entries());
    const own = Object.getOwnPropertyDescriptor(proto, "next");
    let q;
    try {
      Object.defineProperty(proto, "next", { get() { return () => ({ done: true }); }, configurable: true });
      Object.prototype.value = own.value;
      q = new URLSearchParams(p);
    } finally {
      delete Object.prototype.value;
      Object.defineProperty(proto, "next", own);
    }
    expect(q.toString()).toBe("");
  });

  test("a URLSearchParams made from another has pairs of its own", () => {
    const p = new URLSearchParams("a=1&b=2");
    const q = new URLSearchParams(p);
    q.set("a", "3");
    q.append("c", "4");
    expect(p.toString()).toBe("a=1&b=2");
    expect(q.toString()).toBe("a=3&b=2&c=4");
  });

  test("other values convert as ToString does", () => {
    expect(new URLSearchParams(null).toString()).toBe("null=");
    expect(new URLSearchParams(1n).toString()).toBe("1=");
    expect(new URLSearchParams([["\uD800", 2n]]).toString()).toBe("%EF%BF%BD=2");
  });
});
