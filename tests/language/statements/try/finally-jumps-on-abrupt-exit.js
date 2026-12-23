/*---
description: A finally block run by return, break or continue jumps to what encloses the try statement, and runs on every exit
features: [try-finally, for-of, switch]
---*/

describe("jump in a finally block reached from inside a loop or switch", () => {
  test("break leaves the loop around the try statement, not the one inside it", () => {
    const run = () => {
      const seen = [];
      for (const outer of [1, 2]) {
        try {
          for (const inner of [1, 2]) {
            return "returned";
          }
          seen.push("after inner loop");
        } finally {
          seen.push(outer);
          break;
        }
      }
      return seen;
    };

    expect(run()).toEqual([1]);
  });

  test("continue goes on with the loop around the try statement", () => {
    const run = () => {
      const seen = [];
      for (const outer of [1, 2, 3]) {
        try {
          for (const inner of [1, 2]) {
            seen.push(`${outer}.${inner}`);
            if (inner === 1) return "returned";
          }
        } finally {
          continue;
        }
      }
      return seen;
    };

    expect(run()).toEqual(["1.1", "2.1", "3.1"]);
  });

  test("break leaves the loop around the try statement when a switch inside it returns", () => {
    const run = () => {
      const seen = [];
      for (const outer of [1, 2]) {
        try {
          switch (outer) {
            case 1:
              return "returned";
          }
          seen.push("after switch");
        } finally {
          seen.push(outer);
          break;
        }
      }
      return seen;
    };

    expect(run()).toEqual([1]);
  });

  test("a later exception is caught after break replaced a return through a catch clause", () => {
    const caught = () => {
      try {
        throw new Error("first");
      } catch (error) {
        return error.message;
      }
    };
    const run = () => {
      for (const outer of [1]) {
        try {
          for (const inner of [1]) {
            return "returned";
          }
        } catch {
          return "caught";
        } finally {
          break;
        }
      }
      const first = caught();
      try {
        throw new Error("second");
      } catch (error) {
        return [first, error.message];
      }
    };

    expect(run()).toEqual(["first", "second"]);
  });

  test("the iterators on the way out are closed once", () => {
    const seen = [];
    const values = (name) => ({
      [Symbol.iterator]() {
        return {
          next: () => ({ done: false, value: name }),
          return: () => {
            seen.push(`close ${name}`);
            return {};
          },
        };
      },
    });
    const run = () => {
      for (const outer of values("outer")) {
        try {
          for (const inner of values("inner")) {
            return "returned";
          }
        } finally {
          seen.push("finally");
          break;
        }
      }
      return "after";
    };

    expect(run()).toBe("after");
    expect(seen).toEqual(["close inner", "finally", "close outer"]);
  });
});

describe("finally block with statements of its own", () => {
  test("runs for each return when it has a try statement", () => {
    const seen = [];
    const run = (early) => {
      try {
        if (early) return "early";
        return "late";
      } finally {
        try {
          seen.push("cleanup");
        } catch {}
        seen.push("done");
      }
    };

    expect(run(true)).toBe("early");
    expect(run(false)).toBe("late");
    expect(seen).toEqual(["cleanup", "done", "cleanup", "done"]);
  });

  test("runs for each return when it has a loop", () => {
    const seen = [];
    const run = (wanted) => {
      try {
        for (const value of [1, 2]) {
          if (value === wanted) return value;
          if (wanted === 3) return "other";
        }
        return "none";
      } finally {
        for (const step of ["a", "b"]) seen.push(step);
      }
    };

    expect([1, 2, 3, 4].map(run)).toEqual([1, 2, "other", "none"]);
    expect(seen.join("")).toBe("abababab");
  });

  test("keeps the enclosing finally blocks for the returns after it", () => {
    const seen = [];
    const run = (early) => {
      try {
        try {
          if (early) return "early";
          return "late";
        } finally {
          try {
            seen.push("inner");
          } finally {
            seen.push("nested");
          }
        }
      } finally {
        seen.push("outer");
      }
    };

    expect([run(true), run(false)]).toEqual(["early", "late"]);
    expect(seen).toEqual(["inner", "nested", "outer", "inner", "nested", "outer"]);
  });
});
