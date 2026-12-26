/*---
description: Promise.allSettled waits for all promises to settle
features: [Promise.allSettled]
---*/

test("Promise.allSettled with empty array", () => {
  return Promise.allSettled([]).then((v) => {
    expect(v).toEqual([]);
  });
});

test("Promise.allSettled with all fulfilled", () => {
  return Promise.allSettled([
    Promise.resolve(1),
    Promise.resolve(2)
  ]).then((results) => {
    expect(results[0].status).toBe("fulfilled");
    expect(results[0].value).toBe(1);
    expect(results[0] instanceof Object).toBe(true);
    expect(results[1].status).toBe("fulfilled");
    expect(results[1].value).toBe(2);
    expect(results[1] instanceof Object).toBe(true);
  });
});

test("Promise.allSettled with all rejected", () => {
  return Promise.allSettled([
    Promise.reject("err1"),
    Promise.reject("err2")
  ]).then((results) => {
    expect(results[0].status).toBe("rejected");
    expect(results[0].reason).toBe("err1");
    expect(results[1].status).toBe("rejected");
    expect(results[1].reason).toBe("err2");
  });
});

test("Promise.allSettled with mixed outcomes", () => {
  return Promise.allSettled([
    Promise.resolve("ok"),
    Promise.reject("err"),
    Promise.resolve(42)
  ]).then((results) => {
    expect(results[0].status).toBe("fulfilled");
    expect(results[0].value).toBe("ok");
    expect(results[1].status).toBe("rejected");
    expect(results[1].reason).toBe("err");
    expect(results[2].status).toBe("fulfilled");
    expect(results[2].value).toBe(42);
  });
});

test("Promise.allSettled never rejects", () => {
  return Promise.allSettled([
    Promise.reject("a"),
    Promise.reject("b")
  ]).then((results) => {
    expect(results.length).toBe(2);
    expect(results[0].status).toBe("rejected");
    expect(results[1].status).toBe("rejected");
  });
});

test("Promise.allSettled with single fulfilled element", () => {
  return Promise.allSettled([Promise.resolve(1)]).then((results) => {
    expect(results.length).toBe(1);
    expect(results[0].status).toBe("fulfilled");
    expect(results[0].value).toBe(1);
  });
});

test("Promise.allSettled with single rejected element", () => {
  return Promise.allSettled([Promise.reject("err")]).then((results) => {
    expect(results.length).toBe(1);
    expect(results[0].status).toBe("rejected");
    expect(results[0].reason).toBe("err");
  });
});

test("Promise.allSettled creates data properties for result records", () => {
  const calls = [];
  const statusDescriptor = Object.create(null);
  statusDescriptor.set = () => { calls.push("status"); };
  statusDescriptor.configurable = true;
  const valueDescriptor = Object.create(null);
  valueDescriptor.set = () => { calls.push("value"); };
  valueDescriptor.configurable = true;
  const reasonDescriptor = Object.create(null);
  reasonDescriptor.set = () => { calls.push("reason"); };
  reasonDescriptor.configurable = true;
  Object.defineProperty(Object.prototype, "status", statusDescriptor);
  Object.defineProperty(Object.prototype, "value", valueDescriptor);
  Object.defineProperty(Object.prototype, "reason", reasonDescriptor);

  return Promise.allSettled([
    Promise.resolve("ok"),
    Promise.reject("bad")
  ]).then((results) => {
    expect(calls).toEqual([]);
    expect(results[0].status).toBe("fulfilled");
    expect(results[0].value).toBe("ok");
    expect(results[1].status).toBe("rejected");
    expect(results[1].reason).toBe("bad");
  }).finally(() => {
    delete Object.prototype.status;
    delete Object.prototype.value;
    delete Object.prototype.reason;
  });
});

test("Promise.allSettled element functions are anonymous built-ins", () => {
  let resolveElement;
  let rejectElement;

  class NotPromise {
    constructor(executor) {
      executor(() => {}, () => {});
    }

    static resolve(value) {
      return value;
    }
  }

  Promise.allSettled.call(NotPromise, [{
    then(resolve, reject) {
      resolveElement = resolve;
      rejectElement = reject;
    }
  }]);

  const resolveName = Object.getOwnPropertyDescriptor(resolveElement, "name");
  const rejectName = Object.getOwnPropertyDescriptor(rejectElement, "name");
  const resolveProperties = Object.getOwnPropertyNames(resolveElement);
  const rejectProperties = Object.getOwnPropertyNames(rejectElement);

  expect(resolveName.value).toBe("");
  expect(resolveName.writable).toBe(false);
  expect(resolveName.enumerable).toBe(false);
  expect(resolveName.configurable).toBe(true);
  expect(rejectName.value).toBe("");
  expect(rejectName.writable).toBe(false);
  expect(rejectName.enumerable).toBe(false);
  expect(rejectName.configurable).toBe(true);
  expect(resolveProperties.indexOf("name")).toBe(resolveProperties.indexOf("length") + 1);
  expect(rejectProperties.indexOf("name")).toBe(rejectProperties.indexOf("length") + 1);
});

test("Promise.allSettled element functions ignore repeated calls", () => {
  let callCount = 0;

  class NotPromise {
    constructor(executor) {
      executor((values) => {
        callCount += 1;
        expect(values[0].status).toBe("fulfilled");
        expect(values[0].value).toBe("first");
        expect(values[1].status).toBe("fulfilled");
        expect(values[1].value).toBe("second");
      }, () => {
        throw new Error("unexpected rejection");
      });
    }

    static resolve(value) {
      return value;
    }
  }

  Promise.allSettled.call(NotPromise, [
    {
      then(resolve) {
        resolve("first");
        resolve("bad");
      }
    },
    {
      then(resolve) {
        resolve("second");
        resolve("worse");
      }
    }
  ]);

  expect(callCount).toBe(1);
});

test("Promise.allSettled rejects non-iterable arguments", async () => {
  for (const value of [42, null, undefined]) {
    try {
      await Promise.allSettled(value);
      throw new Error("Expected rejection");
    } catch (error) {
      expect(error).toBeInstanceOf(TypeError);
    }
  }
});

test("Promise.allSettled skips IteratorClose when an iterator result accessor throws", async () => {
  for (const property of ["done", "value"]) {
    let returnCalled = 0;
    const sentinel = new Error(property + "-boom");
    const iterable = {
      [Symbol.iterator]() {
        return {
          next() {
            if (property === "done") {
              return {
                get done() {
                  throw sentinel;
                },
                value: 1,
              };
            }
            return {
              done: false,
              get value() {
                throw sentinel;
              },
            };
          },
          return() {
            returnCalled++;
            return { done: true };
          },
        };
      },
    };

    try {
      await Promise.allSettled(iterable);
      throw new Error("Expected rejection");
    } catch (error) {
      expect(error).toBe(sentinel);
      expect(returnCalled).toBe(0);
    }
  }
});

test("Promise.allSettled element functions called after the iteration ended abruptly settle nothing", () => {
  const settled = [];
  const captured = [];
  const sentinel = new Error("boom");

  class NotPromise {
    constructor(executor) {
      executor((value) => settled.push(["resolve", value]), (reason) => settled.push(["reject", reason]));
    }

    static resolve(value) {
      return value;
    }
  }

  const thenable = { then(resolve, reject) { captured.push(resolve, reject); } };
  const iterable = {
    [Symbol.iterator]() {
      let step = 0;
      return {
        next() {
          step++;
          if (step > 2) throw sentinel;
          return { done: false, value: thenable };
        },
      };
    },
  };

  Promise.allSettled.call(NotPromise, iterable);
  expect(settled.length).toBe(1);
  expect(settled[0][0]).toBe("reject");
  expect(settled[0][1]).toBe(sentinel);

  // both functions each thenable got are element functions
  const elements = captured.filter((_, i) => true);
  expect(elements.length).toBe(4);
  for (const fn of elements) expect(fn("late")).toBeUndefined();
  expect(settled.length).toBe(1);
});

// Same rooting exposure as Promise.all: see that file for the rationale.
describe.runIf(typeof Goccia !== "undefined")("Promise.allSettled under explicit GC", () => {
  // A bare gc() usually leaves the freed slot readable; the allocation churn
  // afterwards is what makes a collected value observable.
  const gcChurn = () => {
    Goccia.gc();
    let total = 0;
    for (const i of [1, 2, 3, 4, 5, 6, 7, 8, 9, 10]) {
      const scratch = { a: i * 7.5, b: [i, i + 1], c: "x" + i };
      total += scratch.a + scratch.b[0];
    }
    return total;
  };

  test("survives a collection inside a subclass constructor", () => {
    class P extends Promise {
      constructor(executor) {
        gcChurn();
        super(executor);
      }
    }

    return P.allSettled([Promise.resolve(1), Promise.reject(2)]).then((results) => {
      expect(results.length).toBe(2);
      expect(results[0].status).toBe("fulfilled");
      expect(results[0].value).toBe(1);
      expect(results[1].status).toBe("rejected");
      expect(results[1].reason).toBe(2);
    });
  });
});
