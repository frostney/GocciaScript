/*---
description: >
  Non-strict global reads, typeof, and assignments perform both HasProperty checks required by
  ES2026 §9.1.1.2.1, §9.1.1.2.5, and §9.1.1.2.6 when the global object's prototype chain contains
  a Proxy, without throwing ReferenceError when the second check returns false.
features: [compat-non-strict-mode, Proxy]
---*/

const iterations = Array.from({ length: 40 }, (_, i) => i);

describe("non-strict global prototype-chain second HasProperty", () => {
  test("read returns undefined without invoking get when a Proxy leaves globalThis's prototype chain during the first has", () => {
    const saved = Object.getPrototypeOf(globalThis);
    let getCalls = 0;
    const readLeaving = () => __sloppyLeavingRead;
    try {
      for (const _ of iterations) {
        const leaving = new Proxy({}, {
          has(_target, key) {
            if (key === "__sloppyLeavingRead") {
              Object.setPrototypeOf(globalThis, saved);
              return true;
            }
            return false;
          },
          get(_target, key) {
            if (key === "__sloppyLeavingRead") {
              getCalls += 1;
            }
            return 99;
          },
        });
        Object.setPrototypeOf(globalThis, leaving);
        expect(readLeaving()).toBeUndefined();
      }
      expect(getCalls).toBe(0);
    } finally {
      Object.setPrototypeOf(globalThis, saved);
    }
  });

  test("typeof returns undefined without invoking get when a Proxy leaves globalThis's prototype chain during the first has", () => {
    const saved = Object.getPrototypeOf(globalThis);
    let getCalls = 0;
    const typeofLeaving = () => typeof __sloppyLeavingTypeof;
    try {
      for (const _ of iterations) {
        const leaving = new Proxy({}, {
          has(_target, key) {
            if (key === "__sloppyLeavingTypeof") {
              Object.setPrototypeOf(globalThis, saved);
              return true;
            }
            return false;
          },
          get(_target, key) {
            if (key === "__sloppyLeavingTypeof") {
              getCalls += 1;
            }
            return 99;
          },
        });
        Object.setPrototypeOf(globalThis, leaving);
        expect(typeofLeaving()).toBe("undefined");
      }
      expect(getCalls).toBe(0);
    } finally {
      Object.setPrototypeOf(globalThis, saved);
    }
  });

  test("assignment proceeds to Set and creates a global property when a Proxy leaves globalThis's prototype chain during the first has", () => {
    const saved = Object.getPrototypeOf(globalThis);
    const assignLeaving = (value) => {
      __sloppyLeavingSet = value;
    };
    try {
      for (const i of iterations) {
        delete globalThis.__sloppyLeavingSet;
        const leaving = new Proxy({}, {
          has(_target, key) {
            if (key === "__sloppyLeavingSet") {
              Object.setPrototypeOf(globalThis, saved);
              return true;
            }
            return false;
          },
        });
        Object.setPrototypeOf(globalThis, leaving);
        assignLeaving(i);
        expect(Object.hasOwn(globalThis, "__sloppyLeavingSet")).toBe(true);
        expect(globalThis.__sloppyLeavingSet).toBe(i);
      }
    } finally {
      delete globalThis.__sloppyLeavingSet;
      Object.setPrototypeOf(globalThis, saved);
    }
  });

  test("Proxy on globalThis's prototype chain observes ES2026 trap order for non-strict read, typeof, assignment, compound assignment, and increment", () => {
    const saved = Object.getPrototypeOf(globalThis);
    const target = {};
    const calls = [];
    const staying = new Proxy(target, {
      has(t, key) {
        if (key === "__sloppyStaying") {
          calls.push(["has", t === target, key]);
          return true;
        }
        return false;
      },
      get(t, key, receiver) {
        if (key === "__sloppyStaying") {
          calls.push(["get", t === target, key, receiver === globalThis]);
          return 1;
        }
        return undefined;
      },
      set(t, key, value, receiver) {
        if (key === "__sloppyStaying") {
          calls.push(["set", t === target, key, value, receiver === globalThis]);
          return true;
        }
        return true;
      },
    });
    const doRead = () => __sloppyStaying;
    const doTypeof = () => typeof __sloppyStaying;
    const doAssign = () => {
      __sloppyStaying = 2;
    };
    const doCompound = () => {
      __sloppyStaying += 3;
    };
    const doIncrement = () => __sloppyStaying++;

    Object.setPrototypeOf(globalThis, staying);
    try {
      for (const _ of iterations) {
        expect(doRead()).toBe(1);
        expect(calls.splice(0)).toEqual([
          ["has", true, "__sloppyStaying"],
          ["has", true, "__sloppyStaying"],
          ["get", true, "__sloppyStaying", true],
        ]);

        expect(doTypeof()).toBe("number");
        expect(calls.splice(0)).toEqual([
          ["has", true, "__sloppyStaying"],
          ["has", true, "__sloppyStaying"],
          ["get", true, "__sloppyStaying", true],
        ]);

        doAssign();
        expect(calls.splice(0)).toEqual([
          ["has", true, "__sloppyStaying"],
          ["has", true, "__sloppyStaying"],
          ["set", true, "__sloppyStaying", 2, true],
        ]);

        doCompound();
        expect(calls.splice(0)).toEqual([
          ["has", true, "__sloppyStaying"],
          ["has", true, "__sloppyStaying"],
          ["get", true, "__sloppyStaying", true],
          ["has", true, "__sloppyStaying"],
          ["set", true, "__sloppyStaying", 4, true],
        ]);

        expect(doIncrement()).toBe(1);
        expect(calls.splice(0)).toEqual([
          ["has", true, "__sloppyStaying"],
          ["has", true, "__sloppyStaying"],
          ["get", true, "__sloppyStaying", true],
          ["has", true, "__sloppyStaying"],
          ["set", true, "__sloppyStaying", 2, true],
        ]);
      }
    } finally {
      delete globalThis.__sloppyStaying;
      Object.setPrototypeOf(globalThis, saved);
    }
  });

  test("unresolvable non-strict assignment invokes has once before Set", () => {
    const saved = Object.getPrototypeOf(globalThis);
    const calls = [];
    const missing = new Proxy({}, {
      has(_target, key) {
        if (key === "__sloppyMissing") {
          calls.push("has");
        }
        return false;
      },
      set(_target, key, value, receiver) {
        if (key === "__sloppyMissing") {
          calls.push("set:" + value + ":" + (receiver === globalThis));
        }
        return true;
      },
    });
    const assignMissing = () => {
      __sloppyMissing = 7;
    };

    Object.setPrototypeOf(globalThis, missing);
    try {
      for (const _ of iterations) {
        assignMissing();
        expect(calls.splice(0)).toEqual(["has", "set:7:true"]);
      }
    } finally {
      delete globalThis.__sloppyMissing;
      Object.setPrototypeOf(globalThis, saved);
    }
  });

  test("exceptions thrown by either has trap propagate in non-strict assignments", () => {
    const saved = Object.getPrototypeOf(globalThis);
    const firstErr = new RangeError("first has");
    const secondErr = new RangeError("second has");
    let setCalls = 0;

    const assignFirst = () => {
      __sloppyThrow1 = 1;
    };
    const assignSecond = () => {
      __sloppyThrow2 = 1;
    };

    try {
      Object.setPrototypeOf(globalThis, new Proxy({}, {
        has(_target, key) {
          if (key === "__sloppyThrow1") {
            throw firstErr;
          }
          return false;
        },
        set() {
          setCalls += 1;
          return true;
        },
      }));
      let caught1 = null;
      try {
        assignFirst();
      } catch (e) {
        caught1 = e;
      }
      expect(caught1).toBe(firstErr);

      let count = 0;
      Object.setPrototypeOf(globalThis, new Proxy({}, {
        has(_target, key) {
          if (key === "__sloppyThrow2") {
            count += 1;
            if (count === 2) {
              throw secondErr;
            }
            return true;
          }
          return false;
        },
        set() {
          setCalls += 1;
          return true;
        },
      }));
      let caught2 = null;
      try {
        assignSecond();
      } catch (e) {
        caught2 = e;
      }
      expect(caught2).toBe(secondErr);
      expect(setCalls).toBe(0);
    } finally {
      delete globalThis.__sloppyThrow1;
      delete globalThis.__sloppyThrow2;
      Object.setPrototypeOf(globalThis, saved);
    }
  });
});
