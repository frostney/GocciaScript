/*---
description: >
  Global identifier lookups see own properties of objects on globalThis's prototype chain per
  ES2026 §9.1.1.4.1 HasBinding, and a bare assignment to such a name is the global object's [[Set]]
  (§9.1.1.2.5 SetMutableBinding), which the object that owns the property decides. Where the first
  question runs code, the second one (§9.1.1.2.5, §9.1.1.2.6) can answer differently, and strict code throws.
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

/* a Proxy that says yes to the first question for name and is off the prototype chain by the second */
const leavingProxy = (name) => {
  const saved = Object.getPrototypeOf(globalThis);
  return new Proxy({}, {
    has(_target, key) {
      if (key !== name) return false;
      Object.setPrototypeOf(globalThis, saved);
      return true;
    },
  });
};

describe("strict global name whose owner leaves globalThis's prototype chain during the first has", () => {
  test("throws a ReferenceError on a read", () => {
    const read = () => __strictLeaving;
    for (const _ of iterations) {
      withGlobalPrototype(leavingProxy("__strictLeaving"), () => {
        expect(read).toThrow(ReferenceError);
      });
    }
  });

  test("throws a ReferenceError on typeof", () => {
    const read = () => typeof __strictLeaving;
    for (const _ of iterations) {
      withGlobalPrototype(leavingProxy("__strictLeaving"), () => {
        expect(read).toThrow(ReferenceError);
      });
    }
  });

  test("throws a ReferenceError on an assignment and creates no global", () => {
    const assign = () => {
      __strictLeaving = 1;
    };
    try {
      for (const _ of iterations) {
        withGlobalPrototype(leavingProxy("__strictLeaving"), () => {
          expect(assign).toThrow(ReferenceError);
        });
        expect(Object.hasOwn(globalThis, "__strictLeaving")).toBe(false);
      }
    } finally {
      delete globalThis.__strictLeaving;
    }
  });
});

describe("strict global name a Proxy on globalThis's prototype chain owns", () => {
  const calls = [];
  afterEach(() => {
    calls.length = 0;
  });

  const target = {};
  const staying = new Proxy(target, {
    has(t, key) {
      if (key !== "__strictStaying") return false;
      calls.push(["has", t === target]);
      return true;
    },
    get(t, key, receiver) {
      if (key !== "__strictStaying") return undefined;
      calls.push(["get", t === target, receiver === globalThis]);
      return 1;
    },
    set(t, key, value, receiver) {
      if (key === "__strictStaying") calls.push(["set", t === target, value, receiver === globalThis]);
      return true;
    },
  });
  const has = ["has", true];
  const get = ["get", true, true];
  const set = (value) => ["set", true, value, true];

  test.each([
    ["a read", () => __strictStaying, [has, has, get]],
    ["typeof", () => typeof __strictStaying, [has, has, get]],
    ["an assignment", () => { __strictStaying = 2; }, [has, has, set(2)]],
    [
      "an assignment whose right-hand side runs code",
      () => { __strictStaying = (calls.push(["rhs"]), 3); },
      [has, ["rhs"], has, set(3)],
    ],
    ["a compound assignment", () => { __strictStaying += 4; }, [has, has, get, has, set(5)]],
    ["a logical assignment", () => { __strictStaying &&= 5; }, [has, has, get, has, set(5)]],
    ["an increment", () => __strictStaying++, [has, has, get, has, set(2)]],
    ["a destructuring assignment of an array literal", () => { [__strictStaying] = [6]; }, [has, has, set(6)]],
    [
      "a name in an object pattern",
      () => { ({ a: __strictStaying } = { get a() { calls.push(["getter"]); return 7; } }); },
      [has, ["getter"], has, set(7)],
    ],
    [
      "a name in an array pattern with a default",
      () => { [__strictStaying = (calls.push(["default"]), 8)] = []; },
      [has, ["default"], has, set(8)],
    ],
  ])("sees the trap calls of %s in the standard's order", (_name, run, expected) => {
    withGlobalPrototype(staying, () => {
      for (const _ of iterations) {
        run();
        expect(calls.splice(0)).toEqual(expected);
      }
    });
  });

  test.each([
    ["a read", () => __strictStaying, 1],
    ["typeof", () => typeof __strictStaying, "number"],
  ])("gives its value to %s", (_name, run, expected) => {
    expect(withGlobalPrototype(staying, run)).toBe(expected);
  });

  test.each([
    ["a read", 1, () => __strictThrowing],
    ["a read", 2, () => __strictThrowing],
    ["typeof", 1, () => typeof __strictThrowing],
    ["typeof", 2, () => typeof __strictThrowing],
    ["an assignment", 1, () => { __strictThrowing = 1; }],
    ["an assignment", 2, () => { __strictThrowing = 1; }],
  ])("passes on what its has trap throws: %s, question %d", (_name, question, run) => {
    const boom = new RangeError("has");
    let asked = 0;
    let answered = 0;
    const throwing = new Proxy({}, {
      has(_target, key) {
        if (key !== "__strictThrowing") return false;
        asked += 1;
        if (asked === question) throw boom;
        return true;
      },
      get() { answered += 1; },
      set() { answered += 1; return true; },
    });
    let caught = null;
    withGlobalPrototype(throwing, () => {
      try {
        run();
      } catch (e) {
        caught = e;
      }
    });
    expect(caught).toBe(boom);
    expect(asked).toBe(question);
    expect(answered).toBe(0);
  });

  test("has its handler's has looked up for each question", () => {
    const events = [];
    const handler = {
      get has() {
        events.push("has");
        return undefined;
      },
      get(t, key, receiver) {
        if (key === "__strictGetter") events.push("get");
        return Reflect.get(t, key, receiver);
      },
    };
    withGlobalPrototype(new Proxy({ __strictGetter: 12 }, handler), () => {
      events.length = 0;
      const value = __strictGetter;
      const seen = events.splice(0);
      expect(value).toBe(12);
      expect(seen).toEqual(["has", "has", "get"]);
    });
  });

  test("is asked once for the typeof of a name it does not have", () => {
    let asked = 0;
    const missing = new Proxy({}, {
      has(_target, key) {
        if (key === "__strictMissing") asked += 1;
        return false;
      },
    });
    withGlobalPrototype(missing, () => {
      expect(typeof __strictMissing).toBe("undefined");
    });
    expect(asked).toBe(1);
  });

  test("is asked once when its has trap defines the name on the global object", () => {
    let asked = 0;
    const defining = new Proxy({}, {
      has(_target, key) {
        if (key !== "__strictDefined") return false;
        asked += 1;
        globalThis.__strictDefined = 77;
        return true;
      },
    });
    try {
      withGlobalPrototype(defining, () => {
        expect(__strictDefined).toBe(77);
      });
      expect(asked).toBe(1);
    } finally {
      delete globalThis.__strictDefined;
    }
  });
});

describe("strict assignment to a global name its right-hand side changes", () => {
  test("throws a ReferenceError when the right-hand side deletes the name", () => {
    globalThis.__strictDisappears = 1;
    try {
      expect(() => {
        __strictDisappears = (delete globalThis.__strictDisappears, 2);
      }).toThrow(ReferenceError);
      expect(Object.hasOwn(globalThis, "__strictDisappears")).toBe(false);
    } finally {
      delete globalThis.__strictDisappears;
    }
  });

  test("throws a ReferenceError when the right-hand side creates the name", () => {
    try {
      expect(() => {
        __strictAppears = (globalThis.__strictAppears = 1, 2);
      }).toThrow(ReferenceError);
      expect(globalThis.__strictAppears).toBe(1);
    } finally {
      delete globalThis.__strictAppears;
    }
  });
});

describe("strict assignment to a global name its pattern's source changes", () => {
  test("throws a ReferenceError when the source's getter creates the name", () => {
    const source = {
      get a() {
        globalThis.__strictPattern = 1;
        return 2;
      },
    };
    const assign = () => {
      ({ a: __strictPattern } = source);
    };
    try {
      for (const _ of iterations) {
        expect(assign).toThrow(ReferenceError);
        expect(globalThis.__strictPattern).toBe(1);
        delete globalThis.__strictPattern;
      }
    } finally {
      delete globalThis.__strictPattern;
    }
  });

  test("throws a ReferenceError when the source's getter deletes the name", () => {
    const source = {
      get a() {
        delete globalThis.__strictPattern;
        return 2;
      },
    };
    const assign = () => {
      ({ a: __strictPattern } = source);
    };
    try {
      for (const _ of iterations) {
        globalThis.__strictPattern = 1;
        expect(assign).toThrow(ReferenceError);
        expect(Object.hasOwn(globalThis, "__strictPattern")).toBe(false);
      }
    } finally {
      delete globalThis.__strictPattern;
    }
  });
});

describe("strict global name a deferred module namespace on globalThis's prototype chain owns", () => {
  test("throws a ReferenceError on a read when evaluating the module takes the namespace off the chain", () => {
    withGlobalPrototype(deferredRemovingRead, () => {
      expect(() => deferredRemovedRead).toThrow(ReferenceError);
    });
  });

  test("throws a ReferenceError on typeof when evaluating the module takes the namespace off the chain", () => {
    withGlobalPrototype(deferredRemovingTypeof, () => {
      expect(() => typeof deferredRemovedTypeof).toThrow(ReferenceError);
    });
  });

  test("throws a ReferenceError on an assignment when evaluating the module takes the namespace off the chain", () => {
    try {
      withGlobalPrototype(deferredRemovingSet, () => {
        expect(() => {
          deferredRemovedSet = 99;
        }).toThrow(ReferenceError);
      });
      expect(Object.hasOwn(globalThis, "deferredRemovedSet")).toBe(false);
    } finally {
      delete globalThis.deferredRemovedSet;
    }
  });

  test("gives the export's value when the namespace stays", () => {
    withGlobalPrototype(deferredStaying, () => {
      expect(deferredStayingValue).toBe(44);
    });
  });
});
