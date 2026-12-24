/*---
description: >
  Non-strict reads, typeof and assignments of a global name ask HasProperty twice when a Proxy on the global
  object's prototype chain owns it (ES2026 §9.1.1.4.1 HasBinding, then §9.1.1.2.5 and §9.1.1.2.6), and a second
  answer of false throws nothing. The first question comes before the assigned value is evaluated.
features: [compat-non-strict-mode, Proxy]
---*/

/* A compiled function reaches the JIT's own global helpers after 20 calls, so each case runs 40 times. */
const iterations = Array.from({ length: 40 }, (_, i) => i);

const withGlobalPrototype = (proto, body) => {
  const saved = Object.getPrototypeOf(globalThis);
  Object.setPrototypeOf(globalThis, proto);
  try {
    return body();
  } finally {
    Object.setPrototypeOf(globalThis, saved);
  }
};

describe("non-strict global name whose owner leaves globalThis's prototype chain during the first has", () => {
  let gets = 0;
  const leaving = () => {
    const saved = Object.getPrototypeOf(globalThis);
    return new Proxy({}, {
      has(_target, key) {
        if (key !== "__sloppyLeaving") return false;
        Object.setPrototypeOf(globalThis, saved);
        return true;
      },
      get(_target, key) {
        if (key === "__sloppyLeaving") gets += 1;
        return 99;
      },
    });
  };

  test.each([
    ["a read", () => __sloppyLeaving, undefined],
    ["typeof", () => typeof __sloppyLeaving, "undefined"],
  ])("is undefined for %s, without a get", (_name, run, expected) => {
    gets = 0;
    for (const _ of iterations) {
      expect(withGlobalPrototype(leaving(), run)).toBe(expected);
    }
    expect(gets).toBe(0);
  });

  test("becomes a property of the global object on an assignment", () => {
    const assign = () => {
      __sloppyLeaving = 5;
    };
    try {
      for (const _ of iterations) {
        withGlobalPrototype(leaving(), assign);
        expect(Object.getOwnPropertyDescriptor(globalThis, "__sloppyLeaving")).toEqual({
          value: 5,
          writable: true,
          enumerable: true,
          configurable: true,
        });
        delete globalThis.__sloppyLeaving;
      }
    } finally {
      delete globalThis.__sloppyLeaving;
    }
  });
});

describe("non-strict global name a Proxy on globalThis's prototype chain owns", () => {
  const calls = [];
  afterEach(() => {
    calls.length = 0;
  });

  const target = {};
  const staying = new Proxy(target, {
    has(t, key) {
      if (key !== "__sloppyStaying") return false;
      calls.push(["has", t === target]);
      return true;
    },
    get(t, key, receiver) {
      if (key !== "__sloppyStaying") return undefined;
      calls.push(["get", t === target, receiver === globalThis]);
      return 1;
    },
    set(t, key, value, receiver) {
      if (key === "__sloppyStaying") calls.push(["set", t === target, value, receiver === globalThis]);
      return true;
    },
  });
  const has = ["has", true];
  const get = ["get", true, true];
  const set = (value) => ["set", true, value, true];

  test.each([
    ["a read", () => __sloppyStaying, [has, has, get]],
    ["typeof", () => typeof __sloppyStaying, [has, has, get]],
    ["an assignment", () => { __sloppyStaying = 2; }, [has, has, set(2)]],
    ["a compound assignment", () => { __sloppyStaying += 3; }, [has, has, get, has, set(4)]],
    ["an increment", () => __sloppyStaying++, [has, has, get, has, set(2)]],
  ])("sees the trap calls of %s in the standard's order", (_name, run, expected) => {
    withGlobalPrototype(staying, () => {
      for (const _ of iterations) {
        run();
        expect(calls.splice(0)).toEqual(expected);
      }
    });
  });

  test("is asked once before the set of a name it does not have", () => {
    const seen = [];
    const missing = new Proxy({}, {
      has(_target, key) {
        if (key === "__sloppyMissing") seen.push("has");
        return false;
      },
      set(_target, key, value, receiver) {
        if (key === "__sloppyMissing") seen.push(["set", value, receiver === globalThis]);
        return true;
      },
    });
    const assign = () => {
      __sloppyMissing = 7;
    };
    withGlobalPrototype(missing, () => {
      for (const _ of iterations) {
        assign();
        expect(seen.splice(0)).toEqual(["has", ["set", 7, true]]);
      }
    });
  });

  test.each([1, 2])("passes on what its has trap throws for question %d of an assignment", (question) => {
    const boom = new RangeError("has");
    let asked = 0;
    let sets = 0;
    const throwing = new Proxy({}, {
      has(_target, key) {
        if (key !== "__sloppyThrowing") return false;
        asked += 1;
        if (asked === question) throw boom;
        return true;
      },
      set() {
        sets += 1;
        return true;
      },
    });
    let caught = null;
    withGlobalPrototype(throwing, () => {
      try {
        __sloppyThrowing = 1;
      } catch (e) {
        caught = e;
      }
    });
    expect(caught).toBe(boom);
    expect(asked).toBe(question);
    expect(sets).toBe(0);
  });
});

/* The reference of `name = value` is resolved before the value is evaluated (ES2026 §13.15.2 step 1.a, and
   §13.15.5.3, §13.15.5.5 and §13.15.5.6 for a name in a pattern): the first question comes before the value, the second
   one before the set, and a name the first question does not find is set without a second one. */
describe("non-strict global name assigned a value that runs code", () => {
  const calls = [];
  afterEach(() => {
    calls.length = 0;
    delete globalThis.__sloppyOrder;
  });

  const value = (result) => {
    calls.push("value");
    return result;
  };
  const source = {
    get a() {
      calls.push("getter");
      return 1;
    },
  };
  const named = {
    get __sloppyOrder() {
      calls.push("getter");
      return 1;
    },
  };
  const iterable = {
    [Symbol.iterator]() {
      return {
        next() {
          calls.push("next");
          return { value: undefined, done: false };
        },
        return() {
          calls.push("return");
          return {};
        },
      };
    },
  };

  const finishing = {
    [Symbol.iterator]() {
      let done = true;
      return {
        next() {
          calls.push("next");
          done = !done;
          return { value: undefined, done };
        },
      };
    },
  };

  const answering = (answers) => {
    let asked = 0;
    return new Proxy({}, {
      has(_target, key) {
        if (key !== "__sloppyOrder") return false;
        calls.push("has");
        asked += 1;
        return answers[asked - 1];
      },
      set(_target, key, newValue) {
        if (key === "__sloppyOrder") calls.push(`set ${newValue}`);
        return true;
      },
    });
  };

  const assignments = [
    ["name = value()", () => { __sloppyOrder = value(1); }, ["value"], "set 1"],
    ["[name] = iterable", () => { [__sloppyOrder] = iterable; }, ["next"], "set undefined", ["return"]],
    [
      "[name = value()] = iterable",
      () => { [__sloppyOrder = value(1)] = iterable; },
      ["next", "value"],
      "set 1",
      ["return"],
    ],
    ["[[name]] = [iterable]", () => { [[__sloppyOrder]] = [iterable]; }, ["next"], "set undefined", ["return"]],
    ["[...name] = iterable", () => { [...__sloppyOrder] = finishing; }, ["next", "next"], "set "],
    ["for ([name] of [iterable])", () => { for ([__sloppyOrder] of [iterable]) {} }, ["next"], "set undefined", ["return"]],
    ["({ a: name } = source)", () => { ({ a: __sloppyOrder } = source); }, ["getter"], "set 1"],
    ["({ name } = source)", () => { ({ __sloppyOrder } = named); }, ["getter"], "set 1"],
    ["({ name = value() } = {})", () => { ({ __sloppyOrder = value(1) } = {}); }, ["value"], "set 1"],
    ["with ({}) name = value()", () => { with ({}) __sloppyOrder = value(1); }, ["value"], "set 1"],
    ["with ({}) [name] = iterable", () => { with ({}) [__sloppyOrder] = iterable; }, ["next"], "set undefined", ["return"]],
    ["with ({}) ({ a: name } = source)", () => { with ({}) ({ a: __sloppyOrder } = source); }, ["getter"], "set 1"],
    ["({ ...name } = source)", () => { ({ ...__sloppyOrder } = source); }, ["getter"], "set [object Object]"],
  ];

  test.each(assignments)("asks before the value and before the set: %s", (_text, run, between, set, after = []) => {
    for (const _ of iterations) {
      withGlobalPrototype(answering([true, true]), run);
      expect(calls.splice(0)).toEqual(["has", ...between, "has", set, ...after]);
    }
  });

  test.each(assignments)("still sets a name that is gone by the second question: %s", (_text, run, between, set, after = []) => {
    for (const _ of iterations) {
      withGlobalPrototype(answering([true, false]), run);
      expect(calls.splice(0)).toEqual(["has", ...between, "has", set, ...after]);
    }
  });

  test.each(assignments)("asks no second time for a name it did not find: %s", (_text, run, between, set, after = []) => {
    for (const _ of iterations) {
      withGlobalPrototype(answering([false, true]), run);
      expect(calls.splice(0)).toEqual(["has", ...between, set, ...after]);
    }
  });

  test("evaluates a computed key before it asks", () => {
    for (const _ of iterations) {
      withGlobalPrototype(answering([true, true]), () => {
        ({ [value("a")]: __sloppyOrder } = source);
      });
      expect(calls.splice(0)).toEqual(["value", "has", "getter", "has", "set 1"]);
    }
  });

  test("asks nothing when the value to destructure is null", () => {
    withGlobalPrototype(answering([true, true]), () => {
      expect(() => { ({ a: __sloppyOrder } = null); }).toThrow(new TypeError("Cannot read properties of null (reading 'a')"));
    });
    expect(calls).toEqual([]);
  });

  test("evaluates no member target when the value to destructure is null", () => {
    const target = () => {
      calls.push("target");
      return {};
    };

    expect(() => { ({ a: target().x } = null); }).toThrow(new TypeError("Cannot read properties of null (reading 'a')"));
    expect(calls).toEqual([]);
  });

  test("sets the property its value created, though the first question did not find the name", () => {
    const create = () => {
      __sloppyOrder = (Object.defineProperty(globalThis, "__sloppyOrder", {
        value: 5,
        writable: true,
        configurable: true,
      }), 1);
    };
    for (const _ of iterations) {
      create();
      expect(Object.getOwnPropertyDescriptor(globalThis, "__sloppyOrder")).toEqual({
        value: 1,
        writable: true,
        enumerable: false,
        configurable: true,
      });
      delete globalThis.__sloppyOrder;
    }
  });

  test("recreates the property its value deleted", () => {
    const recreate = () => {
      __sloppyOrder = (delete globalThis.__sloppyOrder, 2);
    };
    for (const _ of iterations) {
      globalThis.__sloppyOrder = 1;
      recreate();
      expect(__sloppyOrder).toBe(2);
    }
  });

  test("does not assign when its value throws", () => {
    const boom = new RangeError("value");
    const assign = () => {
      __sloppyOrder = (() => { throw boom; })();
    };
    for (const _ of iterations) {
      expect(() => withGlobalPrototype(answering([true, true]), assign)).toThrow(boom);
      expect(calls.splice(0)).toEqual(["has"]);
    }
  });
});
