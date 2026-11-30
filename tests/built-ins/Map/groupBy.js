describe("Map.groupBy", () => {
  test("groups array elements by callback result", () => {
    const result = Map.groupBy([1, 2, 3, 4], (n) => n % 2 === 0 ? "even" : "odd");
    expect(result.get("odd")).toEqual([1, 3]);
    expect(result.get("even")).toEqual([2, 4]);
  });

  test("returns a Map", () => {
    const result = Map.groupBy([1], () => "a");
    expect(result.size).toBe(1);
  });

  test("empty array returns empty Map", () => {
    const result = Map.groupBy([], () => "a");
    expect(result.size).toBe(0);
  });

  test("all items in same group", () => {
    const result = Map.groupBy([1, 2, 3], () => "all");
    expect(result.get("all")).toEqual([1, 2, 3]);
  });

  test("callback receives element and index", () => {
    const indices = [];
    Map.groupBy(["a", "b"], (el, idx) => {
      indices.push(idx);
      return "group";
    });
    expect(indices).toEqual([0, 1]);
  });

  test("accepts a Set", () => {
    const result = Map.groupBy(new Set([1, 2, 3, 4]), (n) => n % 2 === 0 ? "even" : "odd");
    expect(result.get("odd")).toEqual([1, 3]);
    expect(result.get("even")).toEqual([2, 4]);
  });

  test("accepts a Map", () => {
    const source = new Map([["a", 1], ["b", 2], ["c", 3]]);
    const result = Map.groupBy(source, ([key, value]) => value > 1 ? "big" : "small");
    expect(result.get("small")).toEqual([["a", 1]]);
    expect(result.get("big")).toEqual([["b", 2], ["c", 3]]);
  });

  test("accepts a string", () => {
    const result = Map.groupBy("aabbc", (ch) => ch);
    expect(result.get("a")).toEqual(["a", "a"]);
    expect(result.get("b")).toEqual(["b", "b"]);
    expect(result.get("c")).toEqual(["c"]);
  });

  test("accepts a custom iterable with Symbol.iterator", () => {
    const iterable = {
      [Symbol.iterator]() {
        let i = 0;
        const values = [5, 10, 15, 20];
        return {
          next() {
            if (i < values.length) {
              const val = values[i];
              i = i + 1;
              return { value: val, done: false };
            }
            return { value: undefined, done: true };
          }
        };
      }
    };
    const result = Map.groupBy(iterable, (n) => n >= 15 ? "high" : "low");
    expect(result.get("low")).toEqual([5, 10]);
    expect(result.get("high")).toEqual([15, 20]);
  });

  test("callback receives correct index for iterables", () => {
    const indices = [];
    Map.groupBy(new Set(["x", "y", "z"]), (el, idx) => {
      indices.push(idx);
      return "group";
    });
    expect(indices).toEqual([0, 1, 2]);
  });

  test("throws TypeError for non-iterable", () => {
    expect(() => Map.groupBy(42, () => "a")).toThrow(TypeError);
    expect(() => Map.groupBy(true, () => "a")).toThrow(TypeError);
    expect(() => Map.groupBy(null, () => "a")).toThrow(TypeError);
  });

  test("empty iterable returns empty Map", () => {
    const result = Map.groupBy(new Set(), () => "a");
    expect(result.size).toBe(0);
  });

  test("NaN keys share one group, and -0 joins +0 under the key +0", () => {
    const result = Map.groupBy([1, 2, 3, 4], (n) => (n < 3 ? NaN : n === 3 ? -0 : 0));
    expect(result.size).toBe(2);
    expect(result.get(NaN)).toEqual([1, 2]);
    expect(result.get(0)).toEqual([3, 4]);
    expect(Object.is([...result.keys()][1], 0)).toBe(true);
  });

  test("object keys group by identity", () => {
    const a = {};
    const b = {};
    const result = Map.groupBy([1, 2, 3], (n) => (n === 2 ? b : a));
    expect(result.size).toBe(2);
    expect(result.get(a)).toEqual([1, 3]);
    expect(result.get(b)).toEqual([2]);
  });

  test("groups keep the order of each key's first value", () => {
    const result = Map.groupBy(["b1", "a1", "c1", "a2", "b2"], (s) => s[0]);
    expect([...result.keys()]).toEqual(["b", "a", "c"]);
    expect(result.get("a")).toEqual(["a1", "a2"]);
  });

  test("groupBy does not call get or set methods a script puts on Map's prototype", () => {
    const { get, set } = Map.prototype;
    let calls = 0;
    const patched = {
      get(k) { calls++; return get.call(this, k); },
      set(k, v) { calls++; return set.call(this, k, v); },
    };
    Map.prototype.get = patched.get;
    Map.prototype.set = patched.set;
    try {
      const result = Map.groupBy([1, 2, 3], (n) => n % 2);
      expect(calls).toBe(0);
      expect(get.call(result, 1)).toEqual([1, 3]);
    } finally {
      Map.prototype.get = get;
      Map.prototype.set = set;
    }
  });

  test("many distinct keys", () => {
    const items = Array.from({ length: 5000 }, (_, i) => i);
    const result = Map.groupBy(items, (i) => i % 2500);
    expect(result.size).toBe(2500);
    expect(result.get(2499)).toEqual([2499, 4999]);
  });
});
