/*---
description: Headers.prototype.entries / keys / values / Symbol.iterator
features: [fetch]
---*/

describe("Headers.prototype.entries", () => {
  test("returns an iterator of [name, value] pairs", () => {
    const h = new Headers({ "X-A": "1", "X-B": "2" });
    const entries = [...h.entries()];
    expect(entries).toEqual([["x-a", "1"], ["x-b", "2"]]);
  });
});

describe("Headers.prototype.keys", () => {
  test("returns an iterator of header names", () => {
    const h = new Headers({ "X-A": "1", "X-B": "2" });
    const keys = [...h.keys()];
    expect(keys).toEqual(["x-a", "x-b"]);
  });
});

describe("Headers.prototype.values", () => {
  test("returns an iterator of header values", () => {
    const h = new Headers({ "X-A": "1", "X-B": "2" });
    const values = [...h.values()];
    expect(values).toEqual(["1", "2"]);
  });
});

describe("Headers[Symbol.iterator]", () => {
  test("is the same as entries", () => {
    const h = new Headers({ "X-A": "1" });
    const fromIter = [...h];
    const fromEntries = [...h.entries()];
    expect(fromIter).toEqual(fromEntries);
  });

  test("works in for...of", () => {
    const h = new Headers({ "X-A": "1", "X-B": "2" });
    const collected = [];
    for (const [name, value] of h) {
      collected.push(name + "=" + value);
    }
    expect(collected).toEqual(["x-a=1", "x-b=2"]);
  });
});

describe("Headers iterators", () => {
  test("are Headers Iterator objects that inherit from %IteratorPrototype%", () => {
    const it = new Headers().keys();
    const proto = Object.getPrototypeOf(it);
    expect(Object.prototype.toString.call(it)).toBe("[object Headers Iterator]");
    expect(Object.getPrototypeOf(proto)).toBe(Object.getPrototypeOf(Object.getPrototypeOf([][Symbol.iterator]())));
    expect(Object.getOwnPropertyNames(proto)).toEqual(["next"]);
  });

  test("see the headers as they are when next() is called", () => {
    const h = new Headers([["a", "1"], ["b", "2"], ["c", "3"]]);
    const seen = [];
    for (const [name] of h) {
      seen.push(name);
      if (name === "a") {
        h.delete("c");
        h.append("d", "4");
      }
    }
    expect(seen).toEqual(["a", "b", "d"]);
  });

  test("give each Set-Cookie value a pair of its own", () => {
    const h = new Headers([["Set-Cookie", "a=1"], ["X-A", "1"], ["Set-Cookie", "b=2"], ["x-a", "2"]]);
    expect([...h]).toEqual([["set-cookie", "a=1"], ["set-cookie", "b=2"], ["x-a", "1, 2"]]);
  });

  test("next() refuses an object that is not a Headers iterator", () => {
    const next = Object.getPrototypeOf(new Headers().keys()).next;
    expect(() => next.call({})).toThrow(TypeError);
  });
});
