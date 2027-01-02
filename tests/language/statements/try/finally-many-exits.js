/*---
description: A finally block that many jumps leave through, or that holds another finally block, runs once for each and goes on where that jump goes
features: [try-finally, for-of, generators, async-await]
---*/

describe("a finally block with many jumps through it", () => {
  test("each return keeps its own value", () => {
    const seen = [];
    const run = (n) => {
      try {
        if (n === 0) return "zero";
        if (n === 1) return "one";
        if (n === 2) return "two";
        if (n === 3) return "three";
        if (n === 4) return;
        if (n === 5) throw "five";
      } finally {
        seen.push(n);
      }
      return "end";
    };

    expect([0, 1, 2, 3, 4, 6].map(run)).toEqual(["zero", "one", "two", "three", undefined, "end"]);
    let thrown;
    try {
      run(5);
    } catch (error) {
      thrown = error;
    }
    expect(thrown).toBe("five");
    expect(seen).toEqual([0, 1, 2, 3, 4, 6, 5]);
  });

  test("break, continue and return each go on at their own target", () => {
    const run = (stop) => {
      const seen = [];
      for (const outer of [1, 2]) {
        for (const inner of [1, 2, 3, 4, 5, 6]) {
          try {
            if (inner === 1) continue;
            if (inner === 2) continue;
            if (inner === 3) continue;
            if (inner === stop) return [...seen, "returned"];
            if (inner === 5) break;
            seen.push(`body ${outer}.${inner}`);
          } finally {
            seen.push(`finally ${outer}.${inner}`);
          }
          seen.push(`after ${outer}.${inner}`);
        }
      }
      return seen;
    };
    const round = (n) => [`finally ${n}.1`, `finally ${n}.2`, `finally ${n}.3`, `body ${n}.4`, `finally ${n}.4`,
      `after ${n}.4`, `finally ${n}.5`];

    expect(run(0)).toEqual([...round(1), ...round(2)]);
    expect(run(4)).toEqual(["finally 1.1", "finally 1.2", "finally 1.3", "returned"]);
  });

  test("a jump of the block replaces the jump through it", () => {
    const run = (n) => {
      const seen = [];
      for (const item of [1, 2, 3]) {
        try {
          if (n === 1) return "one";
          if (n === 2) return "two";
          if (n === 3) return "three";
          if (n === 4) throw new TypeError("four");
        } finally {
          seen.push(item);
          if (item < 3) continue;
          if (n === 5) return "block";
        }
        seen.push("after");
      }
      return seen;
    };

    expect([1, 2, 3, 5].map(run)).toEqual(["one", "two", "three", "block"]);
    expect(() => run(4)).toThrow(TypeError);
    expect(run(6)).toEqual([1, 2, 3, "after"]);
  });

  test("closures keep the variables of the scopes each jump leaves", () => {
    const readers = [];
    const run = (n) => {
      for (const item of [10, 20, 30, 40]) {
        let own = item + n;
        try {
          let inner = own * 2;
          readers.push(() => `${item} ${own} ${inner++}`);
          if (n === 1) continue;
          if (n === 2) continue;
          if (n === 3) continue;
          if (n === 4) return item;
        } finally {
          let last = own + 1;
          readers.push(() => last++);
        }
      }
      return "end";
    };
    run(3);
    run(4);

    expect(readers.map((read) => read())).toEqual(["10 13 26", 14, "20 23 46", 24, "30 33 66", 34, "40 43 86", 44,
      "10 14 28", 15]);
    expect(readers[0]()).toBe("10 13 27");
  });

  test("a for-of loop's iterator closes once, after the block", () => {
    const seen = [];
    const source = (name) => ({
      [Symbol.iterator]: () => ({
        next: () => ({ value: name, done: false }),
        return: () => {
          seen.push(`close ${name}`);
          return {};
        },
      }),
    });
    const run = (n) => {
      for (const a of source("a")) {
        for (const b of source("b")) {
          try {
            if (n === 1) return 1;
            if (n === 2) return 2;
            if (n === 3) return 3;
            if (n === 4) break;
          } finally {
            seen.push(`finally ${n}`);
          }
        }
        return "after";
      }
    };

    expect([1, 3, 4].map(run)).toEqual([1, 3, "after"]);
    expect(seen).toEqual(["finally 1", "close b", "close a", "finally 3", "close b", "close a", "finally 4", "close b",
      "close a"]);
  });
});

describe("an error thrown between a finally block and the jump's target", () => {
  const lineIn = (run, n) => {
    try {
      run(n);
    } catch (error) {
      return Number(error.stack.match(/at run .*?:(\d+):\d+/)[1]);
    }
  };
  const unclosable = { [Symbol.iterator]: () => ({ next: () => ({ done: false }), return: () => 1 }) };

  test("names no jump, whether the block is shared or not", () => {
    const run = (n) => {
      for (const _ of unclosable) {
        try {
          if (n === 1) return n;
          if (n === 2) return n;
          if (n === 3) return n;
          if (n === 4) break;
          if (n === 0) null.missing;
        } finally {
          n += 0;
        }
      }
    };
    const last = lineIn(run, 0) + 2;

    expect([1, 2, 3, 4].map((n) => lineIn(run, n))).toEqual([last, last, last, last]);
  });

  test("names no jump that was not taken", () => {
    const run = (n) => {
      using resource = { [Symbol.dispose]() { throw new TypeError("disposed"); } };
      try {
        if (n === 1) return n;
        if (n === 2) null.missing();
      } finally {
        try { n += 0; } finally { n += 0; }
      }
    };

    expect(lineIn(run, 0)).toBe(lineIn(run, 1));
  });
});

describe("a finally block inside a finally block", () => {
  const nest = (way, seen) => {
    for (const round of [1, 2]) {
      try {
        seen.push("try 1");
        if (way === "return 1") return "first";
        if (way === "break 1") break;
        if (way === "throw 1") throw "first";
      } finally {
        try {
          seen.push("try 2");
          if (way === "return 2") return "second";
          if (way === "continue 2") continue;
          if (way === "throw 2") throw "second";
        } finally {
          try {
            seen.push("try 3");
            if (way === "return 3") return "third";
          } finally {
            seen.push("finally 3");
          }
          seen.push("after 3");
        }
        seen.push("after 2");
      }
      seen.push("after 1");
    }
    return "end";
  };
  const result = (way) => {
    const seen = [];
    let value;
    try {
      value = nest(way, seen);
    } catch (error) {
      value = `thrown ${error}`;
    }
    return [value, seen.join(", ")];
  };
  const inner = "try 2, try 3, finally 3, after 3";

  test("the normal end goes on after each", () => {
    const round = `try 1, ${inner}, after 2, after 1`;
    expect(result("")).toEqual(["end", `${round}, ${round}`]);
  });

  test("a jump or throw of the outer try block passes the blocks inside", () => {
    expect(result("return 1")).toEqual(["first", `try 1, ${inner}, after 2`]);
    expect(result("break 1")).toEqual(["end", `try 1, ${inner}, after 2`]);
    expect(result("throw 1")).toEqual(["thrown first", `try 1, ${inner}, after 2`]);
  });

  test("a jump or throw in the finally block leaves it", () => {
    expect(result("return 2")).toEqual(["second", `try 1, ${inner}`]);
    expect(result("continue 2")).toEqual(["end", `try 1, ${inner}, try 1, ${inner}`]);
    expect(result("throw 2")).toEqual(["thrown second", `try 1, ${inner}`]);
    expect(result("return 3")).toEqual(["third", "try 1, try 2, try 3, finally 3"]);
  });

  test("a closure sees the same variables after each way out", () => {
    const readers = [];
    const run = (way) => {
      let kept = 0;
      try {
        let own = way;
        readers.push(() => `${own} ${kept}`);
        if (way === "return") return kept;
      } finally {
        try {
          kept += 1;
        } finally {
          let last = `${way}!`;
          kept += 1;
          readers.push(() => last);
        }
      }
      return kept;
    };

    expect([run("return"), run("end")]).toEqual([0, 2]);
    expect(readers.map((read) => read())).toEqual(["return 2", "return!", "end 2", "end!"]);
  });
});

describe("a suspended function in nested finally blocks", () => {
  const source = {
    *steps(seen) {
      try {
        yield "try";
      } finally {
        try {
          seen.push(yield "finally");
        } finally {
          seen.push(yield "inner");
        }
        seen.push("after");
      }
      return "end";
    },
  };

  test("a generator's return() runs them and keeps its value", () => {
    const seen = [];
    const steps = source.steps(seen);
    expect(steps.next()).toEqual({ value: "try", done: false });
    expect(steps.return("given")).toEqual({ value: "finally", done: false });
    expect(steps.next(1)).toEqual({ value: "inner", done: false });
    expect(steps.next(2)).toEqual({ value: "given", done: true });
    expect(seen).toEqual([1, 2, "after"]);
  });

  test("a generator's throw() runs them and throws on", () => {
    const seen = [];
    const steps = source.steps(seen);
    steps.next();
    expect(steps.throw("thrown")).toEqual({ value: "finally", done: false });
    steps.next(1);
    let caught;
    try {
      steps.next(2);
    } catch (error) {
      caught = error;
    }
    expect(caught).toBe("thrown");
    expect(seen).toEqual([1, 2, "after"]);
  });

  test("an async function's returned value waits for them", async () => {
    const seen = [];
    const run = async (way) => {
      try {
        if (way === 1) return await Promise.resolve("one");
        if (way === 2) await Promise.reject("two");
      } finally {
        try {
          seen.push(await Promise.resolve(way));
        } finally {
          await null;
          seen.push("inner");
        }
      }
      return "end";
    };

    expect(await run(1)).toBe("one");
    await expect(run(2)).rejects.toBe("two");
    expect(await run(3)).toBe("end");
    expect(seen).toEqual([1, "inner", 2, "inner", 3, "inner"]);
  });
});
