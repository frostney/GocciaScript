/*---
description: >
  Non-strict reads, typeof and assignments of a global name ask HasProperty twice when a Proxy on the global
  object's prototype chain owns it (ES2026 §9.1.1.4.1 HasBinding, then §9.1.1.2.5 and §9.1.1.2.6), and a second
  answer of false throws nothing.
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
