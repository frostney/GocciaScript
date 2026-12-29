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

  test("works the same in assignments, parameters, defaults and loop heads", () => {
    const expected = ["next 1", "done 1", "next 2", "done 2", "value 2", "return"];
    let target;
    const forms = {
      assignment: (iterable) => {
        [, target] = iterable;
        return target;
      },
      parameter: ([, second]) => second,
      "default value": (iterable) => {
        const [, second = 0] = iterable;
        return second;
      },
      "nested pattern": (iterable) => {
        const { inner: [, second] } = { inner: iterable };
        return second;
      },
      "loop head": (iterable) => {
        for (const [, second] of [iterable]) return second;
      },
      "assignment in a loop head": (iterable) => {
        for ([, target] of [iterable]) return target;
      },
      "catch parameter": (iterable) => {
        try {
          throw iterable;
        } catch ([, second]) {
          return second;
        }
      },
    };
    for (const [name, form] of Object.entries(forms)) {
      const log = [];
      expect([name, form(counter(9, log)), log]).toEqual([name, 2, expected]);
    }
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

  test("a next() or a done that throws does not close the iterator", () => {
    const log = [];
    const failing = {
      next: () => {
        throw new RangeError("next failed");
      },
      done: () => ({
        get done() {
          throw new RangeError("done failed");
        },
      }),
    };
    for (const [name, next] of Object.entries(failing)) {
      expect(() => {
        const [, second] = stepping(next, log);
      }).toThrow(new RangeError(`${name} failed`));
    }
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

  test("skips an element of a built-in iterable", () => {
    const pick = (iterable) => {
      const [, second = "none"] = iterable;
      return second;
    };
    expect(pick([1, 2])).toBe(2);
    expect(pick([1])).toBe("none");
    expect(pick("ab")).toBe("b");
    expect(pick(new Set([1, 2]))).toBe(2);
    expect(pick(new Map([[1, 2], [3, 4]]))).toEqual([3, 4]);
    expect(pick(new Uint8Array([1, 2]))).toBe(2);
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
