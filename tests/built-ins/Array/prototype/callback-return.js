/*---
description: A callback a built-in calls returns its value, closes its variables and leaves nothing behind, whatever its body does
features: [Array.prototype.map, Array.prototype.forEach, Array.prototype.reduce, Array.prototype.sort]
---*/

describe("a callback's return to the built-in that called it", () => {
  const numbers = Array.from({ length: 300 }, (_, i) => i);

  test("each call's variables are its own for the closures it makes", () => {
    const readers = numbers.map((n) => {
      let doubled = n * 2;
      return { read: () => doubled, add: (by) => { doubled += by; } };
    });
    readers[7].add(100);
    Goccia.gc();
    expect(readers.map((r) => r.read())).toEqual(numbers.map((n) => (n === 7 ? 114 : n * 2)));
  });

  test("a callback without a return gives undefined", () => {
    expect(numbers.map(() => {}).every((v) => v === undefined)).toBe(true);
    expect([1, 2, 3].map((n) => { if (n > 2) return n; })).toEqual([undefined, undefined, 3]);
  });

  test("a return out of try runs finally and leaves no handler", () => {
    const log = [];
    const results = [1, 2, 3].map((n) => {
      try {
        if (n === 2) throw new Error("two");
        return n;
      } catch (e) {
        return e.message;
      } finally {
        log.push(n);
      }
    });
    expect(results).toEqual([1, "two", 3]);
    expect(log).toEqual([1, 2, 3]);
    expect(() => [1].forEach(() => { throw new RangeError("out"); })).toThrow(RangeError);
  });

  test("a throw in a callback of a callback reaches the handler outside both", () => {
    let seen = 0;
    try {
      numbers.forEach((n) => [n].map((m) => { seen += 1; if (m === 5) throw new Error("five"); return m; }));
    } catch (e) {
      expect(e.message).toBe("five");
    }
    expect(seen).toBe(6);
    expect([1, 2].map((n) => n + 1)).toEqual([2, 3]);
  });

  test("missing, extra, default and rest parameters", () => {
    expect([5, 6].map((value, index, array, none) => [value, index, array.length, none])).toEqual([[5, 0, 2, undefined], [6, 1, 2, undefined]]);
    expect([5, 6].map(() => 1)).toEqual([1, 1]);
    expect([undefined, 6].map((value = 4) => value)).toEqual([4, 6]);
    expect([5, 6].map((...all) => all.length)).toEqual([3, 3]);
  });

  test("a callback that calls functions returns its own value", () => {
    const twice = (n) => n * 2;
    const sum = (n) => (n === 0 ? 0 : n + sum(n - 1));
    expect(numbers.map((n) => twice(n) + 1)).toEqual(numbers.map((n) => n * 2 + 1));
    expect([1, 10, 100].map((n) => sum(n))).toEqual([1, 55, 5050]);
    expect([1, 10, 100].map(sum)).toEqual([1, 55, 5050]);
  });

  test("a callback that collects garbage keeps its result and the accumulator", () => {
    const joined = ["a", "b", "c"].reduce((text, part) => {
      const next = { text: text + part };
      Goccia.gc();
      return next.text;
    }, "");
    expect(joined).toBe("abc");
  });

  test("a bound function, a class method and an accessor's function as callbacks", () => {
    class Scale {
      #by;
      constructor(by) { this.#by = by; }
      apply(n) { return n * this.#by; }
    }
    const scale = new Scale(3);
    expect([1, 2].map(scale.apply, scale)).toEqual([3, 6]);
    expect([1, 2].map(scale.apply.bind(scale))).toEqual([3, 6]);
    expect(() => [1].map(scale.apply)).toThrow(TypeError);
  });

  test("an async callback returns a promise", async () => {
    const promises = [1, 2].map(async (n) => n * 2);
    expect(promises[0] instanceof Promise).toBe(true);
    expect(await Promise.all(promises)).toEqual([2, 4]);
    const failed = [1].map(async () => { throw new TypeError("no"); });
    await expect(failed[0]).rejects.toThrow(TypeError);
  });

  test("a callback that calls its built-in again without end is a RangeError", () => {
    const again = () => [1].map(again);
    expect(again).toThrow(RangeError);
    expect([1, 2].map((n) => n)).toEqual([1, 2]);
  });
});
