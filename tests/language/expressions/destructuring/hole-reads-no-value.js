/*---
description: A hole in an array pattern steps the iterator without reading the skipped value (ES2026 §8.6.3, §13.15.5.5)
features: [destructuring, iterators, generators]
---*/

describe("a hole in an array pattern", () => {
  // Gives the numbers 1 to count and logs next(), each read of done and value, and return().
  const counter = (count, log) => {
    let step = 0;
    return {
      [Symbol.iterator]() {
        return this;
      },
      next() {
        const current = ++step;
        log.push(`next ${current}`);
        return {
          get done() {
            log.push(`done ${current}`);
            return current > count;
          },
          get value() {
            log.push(`value ${current}`);
            return current;
          },
        };
      },
      return() {
        log.push("return");
        return {};
      },
    };
  };

  // Gives whatever next() gives and records whether the iterator was closed.
  const stepping = (next, log) => ({
    [Symbol.iterator]() {
      return { next, return: () => (log.push("return"), {}) };
    },
  });

  test("reads done and not value", () => {
    const log = [];
    const [first, , third] = counter(9, log);
    expect([first, third]).toEqual([1, 3]);
    expect(log).toEqual(["next 1", "done 1", "value 1", "next 2", "done 2", "next 3", "done 3", "value 3", "return"]);
  });

  test("steps once for each of several holes", () => {
    const log = [];
    const [, , third] = counter(9, log);
    expect(third).toBe(3);
    expect(log).toEqual(["next 1", "done 1", "next 2", "done 2", "next 3", "done 3", "value 3", "return"]);
  });

  test("closes the iterator after a pattern of holes only", () => {
    const log = [];
    const [, ,] = counter(9, log);
    expect(log).toEqual(["next 1", "done 1", "next 2", "done 2", "return"]);
  });

  test("before a rest element leaves only the rest's values to be read", () => {
    const log = [];
    const [, ...rest] = counter(3, log);
    expect(rest).toEqual([2, 3]);
    expect(log.filter((entry) => entry.startsWith("value"))).toEqual(["value 2", "value 3"]);
    expect(log.at(-1)).toBe("done 4");
  });

  test("steps an exhausted iterator no further and does not close it", () => {
    const log = [];
    const [first, , , fourth] = counter(1, log);
    expect([first, fourth]).toEqual([1, undefined]);
    expect(log).toEqual(["next 1", "done 1", "value 1", "next 2", "done 2"]);
  });

  let target;
  test.each([
    [
      "an assignment",
      (iterable) => {
        [, target] = iterable;
        return target;
      },
    ],
    ["a parameter", ([, second]) => second],
    [
      "a pattern with a default value",
      (iterable) => {
        const [, second = 0] = iterable;
        return second;
      },
    ],
    [
      "a nested pattern",
      (iterable) => {
        const { inner: [, second] } = { inner: iterable };
        return second;
      },
    ],
    [
      "a declaration in a loop head",
      (iterable) => {
        for (const [, second] of [iterable]) return second;
      },
    ],
    [
      "an assignment in a loop head",
      (iterable) => {
        for ([, target] of [iterable]) return target;
      },
    ],
    [
      "a catch parameter",
      (iterable) => {
        try {
          throw iterable;
        } catch ([, second]) {
          return second;
        }
      },
    ],
  ])("reads done and not value in %s", (_, form) => {
    const log = [];
    expect(form(counter(9, log))).toBe(2);
    expect(log).toEqual(["next 1", "done 1", "next 2", "done 2", "value 2", "return"]);
  });

  test("a value getter that throws is not reached", () => {
    const log = [];
    const [, second] = stepping(
      (() => {
        let step = 0;
        return () =>
          ++step === 1
            ? {
                done: false,
                get value() {
                  throw new RangeError("skipped value");
                },
              }
            : { done: false, value: step };
      })(),
      log,
    );
    expect(second).toBe(2);
    expect(log).toEqual(["return"]);
  });

  test.each([
    [
      "next()",
      () => {
        throw new RangeError("failed");
      },
    ],
    [
      "a done getter",
      () => ({
        get done() {
          throw new RangeError("failed");
        },
      }),
    ],
  ])("does not close the iterator when %s throws", (_, next) => {
    const log = [];
    expect(() => {
      const [, second] = stepping(next, log);
    }).toThrow(RangeError);
    expect(log).toEqual([]);
  });

  test("a result that is not an object is a TypeError", () => {
    const log = [];
    expect(() => {
      const [, second] = stepping(() => 5, log);
    }).toThrow(TypeError);
    expect(log).toEqual([]);
  });

  test("any truthy done ends the iteration", () => {
    const log = [];
    const [, second] = stepping(() => ({ done: "yes" }), log);
    expect(second).toBeUndefined();
    expect(log).toEqual([]);
  });

  test("an element after the hole that throws closes the iterator", () => {
    const log = [];
    expect(() => {
      const [, { inner }] = stepping(() => ({ done: false, value: null }), log);
    }).toThrow(TypeError);
    expect(log).toEqual(["return"]);
  });

  test.each([
    ["an array", [1, 2, 3], 2, [3]],
    ["a string", "abc", "b", ["c"]],
    ["a Set", new Set([1, 2, 3]), 2, [3]],
    ["a Map", new Map([[1, 2], [3, 4], [5, 6]]), [3, 4], [[5, 6]]],
    ["a typed array", new Uint8Array([1, 2, 3]), 2, [3]],
  ])("skips an element of %s", (_, iterable, expected, others) => {
    const [, second, ...rest] = iterable;
    expect(second).toEqual(expected);
    expect(rest).toEqual(others);
  });

  test.each([
    ["an array", [1]],
    ["a string", "a"],
    ["a Set", new Set([1])],
    ["a Map", new Map([[1, 2]])],
    ["a typed array", new Uint8Array([1])],
  ])("ends %s at the hole", (_, iterable) => {
    const [first, , third = "none", ...rest] = iterable;
    expect(first).toEqual([...iterable][0]);
    expect(third).toBe("none");
    expect(rest).toEqual([]);
  });

  test("does not read the skipped value of an array with an iterator of its own", () => {
    const log = [];
    const array = [7, 8, 9];
    array[Symbol.iterator] = () => counter(9, log);
    const [, second] = array;
    expect(second).toBe(2);
    expect(log).toEqual(["next 1", "done 1", "next 2", "done 2", "value 2", "return"]);
  });

  test("does not read the skipped value when the script has replaced a built-in next", () => {
    const log = [];
    const prototype = Object.getPrototypeOf(new Set().values());
    const { next } = prototype;
    let result;
    prototype.next = () => ({
      done: false,
      get value() {
        log.push("value");
        return 1;
      },
    });
    try {
      const [, second] = new Set([5, 6]);
      result = second;
    } finally {
      prototype.next = next;
    }
    expect(result).toBe(1);
    expect(log).toEqual(["value"]);
  });

  test("runs a getter at the skipped index of an array", () => {
    const log = [];
    const array = [1, 2];
    Object.defineProperty(array, 0, { get: () => log.push("getter") });
    const [, second] = array;
    expect(second).toBe(2);
    expect(log).toEqual(["getter"]);
  });

  test("steps a generator past a yield and then closes it", () => {
    const log = [];
    const source = {
      *numbers() {
        try {
          log.push("first");
          yield 1;
          log.push("second");
          yield 2;
          log.push("third");
        } finally {
          log.push("finally");
        }
      },
    };
    const [, second] = source.numbers();
    expect(second).toBe(2);
    expect(log).toEqual(["first", "second", "finally"]);
  });

  test("a generator's yield* does not read the skipped value of its inner iterator", () => {
    const log = [];
    const outer = {
      *numbers() {
        yield* counter(9, log);
      },
    };
    const [, second] = outer.numbers();
    expect(second).toBe(2);
    expect(log.filter((entry) => entry.startsWith("value"))).toEqual(["value 2"]);
  });

  test("gives the same in code that has run often", () => {
    const pick = (iterable) => {
      const [, second, , fourth = "none"] = iterable;
      return `${second} ${fourth}`;
    };
    for (const i of Array.from({ length: 2000 }, (_, index) => index)) {
      const log = [];
      expect(pick(counter(4, log))).toBe("2 4");
      expect(log.filter((entry) => entry.startsWith("value"))).toEqual(["value 2", "value 4"]);
      expect(pick([1, i, 3])).toBe(`${i} none`);
    }
  });
});
