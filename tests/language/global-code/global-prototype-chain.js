/*---
description: >
  Global identifier lookups see own properties of objects on globalThis's prototype chain per
  ES2026 §9.1.1.4.1 HasBinding, and a bare assignment to such a name is the global object's [[Set]]
  (§9.1.1.2.5 SetMutableBinding), which the object that owns the property decides.
---*/

import * as ns from "./helpers/exported-value.js";
import defer * as deferredRemovingRead from "./helpers/deferred-removes-proto-read.js";
import defer * as deferredRemovingTypeof from "./helpers/deferred-removes-proto-typeof.js";
import defer * as deferredRemovingSet from "./helpers/deferred-removes-proto-set.js";
import defer * as deferredStaying from "./helpers/deferred-stays-proto.js";

test("global scope lookup sees Array length on globalThis prototype chain", () => {
  const originalProto = Object.getPrototypeOf(globalThis);
  try {
    const arr = [1, 2];
    Object.setPrototypeOf(globalThis, arr);
    expect(typeof length).toBe("number");
    expect(length).toBe(2);
  } finally {
    Object.setPrototypeOf(globalThis, originalProto);
  }
});

test("global scope lookup sees String object length on globalThis prototype chain", () => {
  const originalProto = Object.getPrototypeOf(globalThis);
  try {
    const str = new String("abc");
    Object.setPrototypeOf(globalThis, str);
    expect(typeof length).toBe("number");
    expect(length).toBe(3);
  } finally {
    Object.setPrototypeOf(globalThis, originalProto);
  }
});

test("global scope lookup sees module namespace exports on globalThis prototype chain", () => {
  const originalProto = Object.getPrototypeOf(globalThis);
  try {
    Object.setPrototypeOf(globalThis, ns);
    expect(typeof exportedFromNamespace).toBe("number");
    expect(exportedFromNamespace).toBe(41);
  } finally {
    Object.setPrototypeOf(globalThis, originalProto);
  }
});

test("bare assignment to an Array's length on globalThis prototype chain adds a global property", () => {
  const originalProto = Object.getPrototypeOf(globalThis);
  try {
    const arr = [1, 2];
    Object.setPrototypeOf(globalThis, arr);
    length = 5;
    expect(Object.hasOwn(globalThis, "length")).toBe(true);
    expect(globalThis.length).toBe(5);
    expect(arr.length).toBe(2);
  } finally {
    delete globalThis.length;
    Object.setPrototypeOf(globalThis, originalProto);
  }
});

test("bare assignment to a String object's length on globalThis prototype chain throws", () => {
  const originalProto = Object.getPrototypeOf(globalThis);
  try {
    Object.setPrototypeOf(globalThis, new String("abc"));
    expect(() => {
      length = 5;
    }).toThrow(TypeError);
    expect(Object.hasOwn(globalThis, "length")).toBe(false);
    expect(length).toBe(3);
  } finally {
    delete globalThis.length;
    Object.setPrototypeOf(globalThis, originalProto);
  }
});

test("bare assignment to a frozen Array's length on globalThis prototype chain throws", () => {
  const originalProto = Object.getPrototypeOf(globalThis);
  try {
    Object.setPrototypeOf(globalThis, Object.freeze([1, 2]));
    expect(() => {
      length = 5;
    }).toThrow(TypeError);
    expect(Object.hasOwn(globalThis, "length")).toBe(false);
    expect(length).toBe(2);
  } finally {
    delete globalThis.length;
    Object.setPrototypeOf(globalThis, originalProto);
  }
});

test("bare assignment to a module namespace export on globalThis prototype chain throws", () => {
  const originalProto = Object.getPrototypeOf(globalThis);
  try {
    Object.setPrototypeOf(globalThis, ns);
    expect(() => {
      exportedFromNamespace = 1;
    }).toThrow(TypeError);
    expect(Object.hasOwn(globalThis, "exportedFromNamespace")).toBe(false);
    expect(exportedFromNamespace).toBe(41);
  } finally {
    delete globalThis.exportedFromNamespace;
    Object.setPrototypeOf(globalThis, originalProto);
  }
});

describe("strict global prototype-chain second HasProperty", () => {
  const iterations = Array.from({ length: 40 }, (_, i) => i);

  test("read throws ReferenceError when a Proxy leaves globalThis's prototype chain during the first has", () => {
    const saved = Object.getPrototypeOf(globalThis);
    const readLeaving = () => __strictLeavingRead;
    try {
      for (const _ of iterations) {
        Object.setPrototypeOf(globalThis, new Proxy({}, {
          has(_target, key) {
            if (key === "__strictLeavingRead") {
              Object.setPrototypeOf(globalThis, saved);
              return true;
            }
            return false;
          },
        }));
        expect(readLeaving).toThrow(ReferenceError);
      }
    } finally {
      Object.setPrototypeOf(globalThis, saved);
    }
  });

  test("typeof throws ReferenceError when a Proxy leaves globalThis's prototype chain during the first has", () => {
    const saved = Object.getPrototypeOf(globalThis);
    const typeofLeaving = () => typeof __strictLeavingTypeof;
    try {
      for (const _ of iterations) {
        Object.setPrototypeOf(globalThis, new Proxy({}, {
          has(_target, key) {
            if (key === "__strictLeavingTypeof") {
              Object.setPrototypeOf(globalThis, saved);
              return true;
            }
            return false;
          },
        }));
        expect(typeofLeaving).toThrow(ReferenceError);
      }
    } finally {
      Object.setPrototypeOf(globalThis, saved);
    }
  });

  test("assignment throws ReferenceError without creating a global when a Proxy leaves globalThis's prototype chain during the first has", () => {
    const saved = Object.getPrototypeOf(globalThis);
    const assignLeaving = (value) => {
      __strictLeavingSet = value;
    };
    try {
      for (const i of iterations) {
        delete globalThis.__strictLeavingSet;
        Object.setPrototypeOf(globalThis, new Proxy({}, {
          has(_target, key) {
            if (key === "__strictLeavingSet") {
              Object.setPrototypeOf(globalThis, saved);
              return true;
            }
            return false;
          },
        }));
        expect(() => assignLeaving(i)).toThrow(ReferenceError);
        expect(Object.hasOwn(globalThis, "__strictLeavingSet")).toBe(false);
      }
    } finally {
      delete globalThis.__strictLeavingSet;
      Object.setPrototypeOf(globalThis, saved);
    }
  });

  test("Proxy on globalThis's prototype chain observes ES2026 trap order, arguments, and receiver for read, typeof, and assignment", () => {
    const saved = Object.getPrototypeOf(globalThis);
    const target = {};
    const calls = [];
    const staying = new Proxy(target, {
      has(t, key) {
        if (key === "__strictStaying") {
          calls.push(["has", t === target, key]);
          return true;
        }
        return false;
      },
      get(t, key, receiver) {
        if (key === "__strictStaying") {
          calls.push(["get", t === target, key, receiver === globalThis]);
          return 1;
        }
        return undefined;
      },
      set(t, key, value, receiver) {
        if (key === "__strictStaying") {
          calls.push(["set", t === target, key, value, receiver === globalThis]);
          return true;
        }
        return true;
      },
    });
    const doRead = () => __strictStaying;
    const doTypeof = () => typeof __strictStaying;
    const doAssign = () => {
      __strictStaying = 2;
    };
    const doAssignWithSideEffect = () => {
      __strictStaying = (calls.push(["rhs"]), 3);
    };
    const doCompound = () => {
      __strictStaying += 4;
    };
    const doLogical = () => {
      __strictStaying &&= 5;
    };
    const doIncrement = () => __strictStaying++;
    const doDestructure = () => {
      [__strictStaying] = [6];
    };

    Object.setPrototypeOf(globalThis, staying);
    try {
      for (const _ of iterations) {
        expect(doRead()).toBe(1);
        expect(calls.splice(0)).toEqual([
          ["has", true, "__strictStaying"],
          ["has", true, "__strictStaying"],
          ["get", true, "__strictStaying", true],
        ]);

        expect(doTypeof()).toBe("number");
        expect(calls.splice(0)).toEqual([
          ["has", true, "__strictStaying"],
          ["has", true, "__strictStaying"],
          ["get", true, "__strictStaying", true],
        ]);

        doAssign();
        expect(calls.splice(0)).toEqual([
          ["has", true, "__strictStaying"],
          ["has", true, "__strictStaying"],
          ["set", true, "__strictStaying", 2, true],
        ]);

        doAssignWithSideEffect();
        expect(calls.splice(0)).toEqual([
          ["has", true, "__strictStaying"],
          ["rhs"],
          ["has", true, "__strictStaying"],
          ["set", true, "__strictStaying", 3, true],
        ]);

        doCompound();
        expect(calls.splice(0)).toEqual([
          ["has", true, "__strictStaying"],
          ["has", true, "__strictStaying"],
          ["get", true, "__strictStaying", true],
          ["has", true, "__strictStaying"],
          ["set", true, "__strictStaying", 5, true],
        ]);

        doLogical();
        expect(calls.splice(0)).toEqual([
          ["has", true, "__strictStaying"],
          ["has", true, "__strictStaying"],
          ["get", true, "__strictStaying", true],
          ["has", true, "__strictStaying"],
          ["set", true, "__strictStaying", 5, true],
        ]);

        expect(doIncrement()).toBe(1);
        expect(calls.splice(0)).toEqual([
          ["has", true, "__strictStaying"],
          ["has", true, "__strictStaying"],
          ["get", true, "__strictStaying", true],
          ["has", true, "__strictStaying"],
          ["set", true, "__strictStaying", 2, true],
        ]);

        doDestructure();
        expect(calls.splice(0)).toEqual([
          ["has", true, "__strictStaying"],
          ["has", true, "__strictStaying"],
          ["set", true, "__strictStaying", 6, true],
        ]);
      }
    } finally {
      delete globalThis.__strictStaying;
      Object.setPrototypeOf(globalThis, saved);
    }
  });

  test("Proxy without a has trap still runs a handler has getter twice", () => {
    const saved = Object.getPrototypeOf(globalThis);
    const events = [];
    const proxy = new Proxy({ __handlerGetterProp: 12 }, {
      get has() {
        events.push("get-has");
        return undefined;
      },
      get(target, key, receiver) {
        if (key === "__handlerGetterProp") {
          events.push("get:" + (receiver === globalThis));
        }
        return target[key];
      },
    });
    const doRead = () => __handlerGetterProp;

    Object.setPrototypeOf(globalThis, proxy);
    try {
      expect(doRead()).toBe(12);
      expect(events).toEqual(["get-has", "get-has", "get:true"]);
    } finally {
      Object.setPrototypeOf(globalThis, saved);
    }
  });

  test("exceptions thrown by either has trap pass through for read, typeof, and assignment", () => {
    const saved = Object.getPrototypeOf(globalThis);
    const firstErr = new RangeError("first has");
    const secondErr = new RangeError("second has");

    const catchError = (fn) => {
      try {
        fn();
      } catch (e) {
        return e;
      }
      return null;
    };

    try {
      let getOrSetCalls = 0;
      const makeThrowingProxy = (name, throwOnCall, err) => {
        let count = 0;
        return new Proxy({}, {
          has(_target, key) {
            if (key === name) {
              count += 1;
              if (count === throwOnCall) {
                throw err;
              }
              return true;
            }
            return false;
          },
          get() {
            getOrSetCalls += 1;
            return 1;
          },
          set() {
            getOrSetCalls += 1;
            return true;
          },
        });
      };

      Object.setPrototypeOf(globalThis, makeThrowingProxy("__throwRead1", 1, firstErr));
      expect(catchError(() => __throwRead1)).toBe(firstErr);

      Object.setPrototypeOf(globalThis, makeThrowingProxy("__throwRead2", 2, secondErr));
      expect(catchError(() => __throwRead2)).toBe(secondErr);

      Object.setPrototypeOf(globalThis, makeThrowingProxy("__throwType1", 1, firstErr));
      expect(catchError(() => typeof __throwType1)).toBe(firstErr);

      Object.setPrototypeOf(globalThis, makeThrowingProxy("__throwType2", 2, secondErr));
      expect(catchError(() => typeof __throwType2)).toBe(secondErr);

      Object.setPrototypeOf(globalThis, makeThrowingProxy("__throwSet1", 1, firstErr));
      expect(catchError(() => { __throwSet1 = 1; })).toBe(firstErr);

      Object.setPrototypeOf(globalThis, makeThrowingProxy("__throwSet2", 2, secondErr));
      expect(catchError(() => { __throwSet2 = 1; })).toBe(secondErr);

      expect(getOrSetCalls).toBe(0);
    } finally {
      delete globalThis.__throwSet1;
      delete globalThis.__throwSet2;
      Object.setPrototypeOf(globalThis, saved);
    }
  });

  test("unresolvable typeof invokes has once and returns undefined", () => {
    const saved = Object.getPrototypeOf(globalThis);
    let hasCalls = 0;
    const missing = new Proxy({}, {
      has(_target, key) {
        if (key === "__strictMissingTypeof") {
          hasCalls += 1;
        }
        return false;
      },
    });
    const doTypeof = () => typeof __strictMissingTypeof;

    Object.setPrototypeOf(globalThis, missing);
    try {
      expect(doTypeof()).toBe("undefined");
      expect(hasCalls).toBe(1);
    } finally {
      Object.setPrototypeOf(globalThis, saved);
    }
  });

  test("defining an own global property during the first has satisfies the second HasProperty without re-entering the Proxy", () => {
    const saved = Object.getPrototypeOf(globalThis);
    let hasCalls = 0;
    const defining = new Proxy({}, {
      has(_target, key) {
        if (key === "__definedInFirstHas") {
          hasCalls += 1;
          globalThis.__definedInFirstHas = 77;
          return true;
        }
        return false;
      },
    });
    Object.setPrototypeOf(globalThis, defining);
    try {
      expect(__definedInFirstHas).toBe(77);
      expect(hasCalls).toBe(1);
    } finally {
      delete globalThis.__definedInFirstHas;
      Object.setPrototypeOf(globalThis, saved);
    }
  });

  test("strict assignment to a name that disappears or appears while the right-hand side runs throws ReferenceError", () => {
    globalThis.__strictDisappear = 1;
    try {
      expect(() => {
        __strictDisappear = (delete globalThis.__strictDisappear, 2);
      }).toThrow(ReferenceError);
      expect(Object.hasOwn(globalThis, "__strictDisappear")).toBe(false);

      delete globalThis.__strictAppear;
      expect(() => {
        __strictAppear = (globalThis.__strictAppear = 1, 2);
      }).toThrow(ReferenceError);
      expect(globalThis.__strictAppear).toBe(1);
    } finally {
      delete globalThis.__strictDisappear;
      delete globalThis.__strictAppear;
    }
  });

  test("deferred module namespace that removes itself from globalThis's prototype chain during evaluation throws ReferenceError on read, typeof, and assignment", () => {
    const saved = Object.getPrototypeOf(globalThis);
    try {
      Object.setPrototypeOf(globalThis, deferredRemovingRead);
      expect(() => deferredRemovedRead).toThrow(ReferenceError);

      Object.setPrototypeOf(globalThis, deferredRemovingTypeof);
      expect(() => typeof deferredRemovedTypeof).toThrow(ReferenceError);

      Object.setPrototypeOf(globalThis, deferredRemovingSet);
      expect(() => {
        deferredRemovedSet = 99;
      }).toThrow(ReferenceError);
      expect(Object.hasOwn(globalThis, "deferredRemovedSet")).toBe(false);

      Object.setPrototypeOf(globalThis, deferredStaying);
      expect(deferredStayingValue).toBe(44);
      expect(typeof deferredStayingValue).toBe("number");
      expect(deferredStayingValue).toBe(44);
    } finally {
      delete globalThis.deferredRemovedSet;
      Object.setPrototypeOf(globalThis, saved);
    }
  });
});
