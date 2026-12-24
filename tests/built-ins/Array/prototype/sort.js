/*---
description: Array.prototype.sort (mutating)
features: [Array.prototype.sort]
---*/

describe("Array.prototype.sort", () => {
  test("default sort (string comparison)", () => {
    const arr = ["banana", "apple", "cherry"];
    const result = arr.sort();
    expect(result).toBe(arr);
    expect(arr[0]).toBe("apple");
    expect(arr[1]).toBe("banana");
    expect(arr[2]).toBe("cherry");
  });

  test("numeric sort with comparator", () => {
    const arr = [10, 1, 21, 2];
    arr.sort((a, b) => a - b);
    expect(arr).toEqual([1, 2, 10, 21]);
  });

  test("descending sort", () => {
    const arr = [3, 1, 4, 1, 5];
    arr.sort((a, b) => b - a);
    expect(arr).toEqual([5, 4, 3, 1, 1]);
  });

  test("sort returns the same array", () => {
    const arr = [3, 2, 1];
    const sorted = arr.sort((a, b) => a - b);
    expect(sorted).toBe(arr);
  });

  test("sort already sorted array", () => {
    const arr = [1, 2, 3];
    arr.sort((a, b) => a - b);
    expect(arr).toEqual([1, 2, 3]);
  });

  test("default sort with Infinity values", () => {
    const arr = [3, Infinity, 1, -Infinity, 2];
    arr.sort((a, b) => a - b);
    expect(arr[0]).toBe(-Infinity);
    expect(arr[1]).toBe(1);
    expect(arr[2]).toBe(2);
    expect(arr[3]).toBe(3);
    expect(arr[4]).toBe(Infinity);
  });

  test("default sort with NaN sorts NaN last", () => {
    const arr = [3, NaN, 1, 2];
    arr.sort((a, b) => {
      if (Number.isNaN(a)) return 1;
      if (Number.isNaN(b)) return -1;
      return a - b;
    });
    expect(arr[0]).toBe(1);
    expect(arr[1]).toBe(2);
    expect(arr[2]).toBe(3);
    expect(Number.isNaN(arr[3])).toBe(true);
  });

  test("sort mutates the original array", () => {
    const arr = [3, 1, 2];
    arr.sort((a, b) => a - b);
    expect(arr).toEqual([1, 2, 3]);
  });

  test("sort with empty array", () => {
    const arr = [];
    arr.sort();
    expect(arr).toEqual([]);
  });

  test("sort with single element", () => {
    const arr = [1];
    arr.sort();
    expect(arr).toEqual([1]);
  });

  test("sort neither reads nor writes the element of a length-1 array-like", () => {
    let lengthReads = 0;
    let accesses = 0;
    const obj = {
      get length() { lengthReads += 1; return 1; },
      get 0() { accesses += 1; return 0; },
      set 0(value) { accesses += 1; },
    };
    expect(Array.prototype.sort.call(obj)).toBe(obj);
    expect(lengthReads).toBe(1);
    expect(accesses).toBe(0);
  });

  test("sort performs no property operation but the length read on a length-0 or length-1 array-like", () => {
    for (const target of [{ length: 1, 0: "a" }, { length: 0 }]) {
      const log = [];
      const proxy = new Proxy(target, {
        get(t, key, receiver) { log.push("get " + String(key)); return Reflect.get(t, key, receiver); },
        set(t, key, value, receiver) { log.push("set " + String(key)); return Reflect.set(t, key, value, receiver); },
        has(t, key) { log.push("has " + String(key)); return Reflect.has(t, key); },
        deleteProperty(t, key) { log.push("delete " + String(key)); return Reflect.deleteProperty(t, key); },
      });
      expect(Array.prototype.sort.call(proxy)).toBe(proxy);
      expect(log).toEqual(["get length"]);
    }
  });

  test("sort returns a frozen length-1 array and a length-1 string's wrapper unchanged", () => {
    const frozen = Object.freeze([1]);
    expect(frozen.sort()).toBe(frozen);
    const wrapper = Array.prototype.sort.call("a");
    expect(typeof wrapper).toBe("object");
    expect(String(wrapper)).toBe("a");
  });

  test("sort rejects a non-callable comparator before reading the length", () => {
    let lengthReads = 0;
    const obj = { get length() { lengthReads += 1; return 1; } };
    expect(() => Array.prototype.sort.call(obj, 1)).toThrow(TypeError);
    expect(lengthReads).toBe(0);
  });

  test("sort with equal elements", () => {
    const arr = [1, 1, 1];
    arr.sort((a, b) => a - b);
    expect(arr).toEqual([1, 1, 1]);
  });

  test("sort is stable when comparator returns zero", () => {
    const arr = [
      { group: 1, id: "a" },
      { group: 1, id: "b" },
      { group: 0, id: "c" },
      { group: 1, id: "d" },
    ];

    arr.sort((a, b) => a.group - b.group);

    expect(arr.map((item) => item.id).join("")).toBe("cabd");
  });

  test("sort is stable and complete at every length up to 70", () => {
    for (const length of Array.from({ length: 71 }, (_, i) => i)) {
      const items = Array.from({ length }, (_, i) => ({ key: (i * 7919) % 11, place: i }));
      const calls = { count: 0 };
      const sorted = [...items].sort((a, b) => { calls.count += 1; return a.key - b.key; });
      expect(sorted.length).toBe(length);
      expect(sorted.every((item, i) => i === 0 || sorted[i - 1].key < item.key ||
        (sorted[i - 1].key === item.key && sorted[i - 1].place < item.place))).toBe(true);
      expect(new Set(sorted).size).toBe(length);
      expect(calls.count <= length * 7).toBe(true);
    }
  });

  test("the comparator's result is converted to a number", () => {
    const by = (convert) => [3, 1, 2].sort((a, b) => convert(a - b));
    expect(by((d) => String(d))).toEqual([1, 2, 3]);
    expect(by((d) => d / 1000)).toEqual([1, 2, 3]);
    expect(by((d) => ({ valueOf: () => d }))).toEqual([1, 2, 3]);
    expect(by((d) => (d < 0 ? -Infinity : -0))).toEqual([1, 2, 3]);
    expect(by(() => NaN)).toEqual([3, 1, 2]);
    expect(by(() => undefined)).toEqual([3, 1, 2]);
    expect(by((d) => d > 0)).toEqual([3, 1, 2]);
    expect(() => by((d) => BigInt(d))).toThrow(TypeError);
    expect(() => by(() => Symbol("s"))).toThrow(TypeError);
  });

  test("a comparator that throws leaves the array as it was", () => {
    const arr = [3, 1, 2, 5, 4];
    let calls = 0;
    expect(() => arr.sort((a, b) => {
      calls += 1;
      if (calls === 4) throw new RangeError("stop");
      return a - b;
    })).toThrow(RangeError);
    expect(calls).toBe(4);
    expect(arr).toEqual([3, 1, 2, 5, 4]);
  });

  test("a comparator that collects garbage or changes the array sorts the values read before it ran", () => {
    const arr = ["d", "b", "c", "a"].map((name) => ({ name }));
    const [d, b, c, a] = arr;
    arr.sort((x, y) => {
      Goccia.gc();
      arr.length = 0;
      return x.name < y.name ? -1 : 1;
    });
    expect(arr).toEqual([a, b, c, d]);
  });

  test("default sort converts to string comparison", () => {
    const arr = [80, 9, 700, 40, 1, 5, 200];
    arr.sort();
    expect(arr).toEqual([1, 200, 40, 5, 700, 80, 9]);
  });

  test("sort moves undefined after defined values", () => {
    const arr = [undefined, "z", "a"];
    arr.sort();
    expect(arr[0]).toBe("a");
    expect(arr[1]).toBe("z");
    expect(arr[2]).toBe(undefined);
  });

  test("sort moves undefined after defined values with comparator", () => {
    const arr = [undefined, "z", "a"];
    arr.sort(() => -1);
    expect(arr[2]).toBe(undefined);
  });

  test("sort moves holes to end in sparse array", () => {
    const arr = [3, , 1];
    arr.sort();
    expect(arr[0]).toBe(1);
    expect(arr[1]).toBe(3);
    expect(2 in arr).toBe(false);
    expect(arr.length).toBe(3);
  });

  test("in operator sees array accessors without invoking getters", () => {
    const arr = [0, , 2];
    let ownGetterCalls = 0;
    let protoGetterCalls = 0;

    Object.defineProperty(arr, "1", {
      configurable: true,
      get() {
        ownGetterCalls++;
        return 1;
      },
    });
    Object.defineProperty(Array.prototype, "3", {
      configurable: true,
      get() {
        protoGetterCalls++;
        return 3;
      },
    });

    try {
      expect(1 in arr).toBe(true);
      expect(3 in arr).toBe(true);
      expect(ownGetterCalls).toBe(0);
      expect(protoGetterCalls).toBe(0);
    } finally {
      delete Array.prototype[3];
    }
  });

  test("sort on an array with a named property writes own elements without calling an inherited setter", () => {
    let calls = "";
    Object.defineProperty(Array.prototype, "0", {
      set(value) { calls += value; },
      configurable: true,
    });
    try {
      const arr = [1, 2, 3];
      arr.named = true;
      arr.sort((a, b) => b - a);
      expect(calls).toBe("");
      expect(Array.from(arr)).toEqual([3, 2, 1]);
    } finally {
      delete Array.prototype[0];
    }
  });

  test("sort on an array with a named property writes own elements past an inherited read-only index", () => {
    Object.defineProperty(Array.prototype, "0", {
      value: "ro",
      writable: false,
      configurable: true,
    });
    try {
      const arr = [1, 2, 3];
      arr.named = true;
      arr.sort((a, b) => b - a);
      expect(Array.from(arr)).toEqual([3, 2, 1]);
    } finally {
      delete Array.prototype[0];
    }
  });
});
