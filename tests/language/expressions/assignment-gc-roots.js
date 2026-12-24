/*---
description: Assignment and update expressions keep their temporaries reachable during explicit GC
features: [Goccia.gc, Symbol.toPrimitive, import-defer]
---*/

import defer * as deferredGlobalNs from "./helpers/deferred-global-store-target.js";

const hasGoccia = typeof Goccia !== "undefined";

// The base, the key and the assigned value of an assignment may live only in
// engine-internal temporaries while the expression is being evaluated, so a
// collection that runs from inside the key conversion, the right-hand side or
// the setter can free them. The allocation churn after gc() is what makes a
// freed slot observable; a bare gc() usually leaves it readable.
const churn = () => {
  Goccia.gc();
  let total = 0;
  for (const i of [1, 2, 3, 4, 5, 6, 7, 8, 9, 10]) {
    const scratch = { a: i * 7.5, b: [i, i + 1], c: "x" + i };
    total += scratch.a + scratch.b[0];
  }
  return total;
};

describe.runIf(hasGoccia)("assignment expression GC roots", () => {
  test("a computed store survives a collecting right-hand side", () => {
    const target = {};
    target[{ toString: () => "computed" }] = (() => {
      churn();
      return "assigned";
    })();

    expect(target.computed).toBe("assigned");
  });

  test("a transient base survives a collecting key expression", () => {
    let observed = null;
    const makeTarget = () => ({
      set slot(value) {
        observed = value;
      },
    });

    makeTarget()[(churn(), "slot")] = "through-setter";

    expect(observed).toBe("through-setter");
  });

  test("a key converted by Symbol.toPrimitive does not lose the value", () => {
    let stored = null;
    const target = {
      set converted(value) {
        stored = value;
      },
    };

    // The value is evaluated before the key is converted, so it is live across
    // the guest [Symbol.toPrimitive] call and everything that collects inside it.
    target[{
      [Symbol.toPrimitive]() {
        churn();
        return "converted";
      },
    }] = "via-toPrimitive";

    expect(stored).toBe("via-toPrimitive");
  });

  test("a key that is also the assigned value survives the store", () => {
    let storedTag = null;
    const target = {
      set alias(value) {
        churn();
        storedTag = value.tag;
      },
    };
    // After the pop, the same object is the key AND the value, and nothing but
    // the engine's temporaries refers to it.
    const holder = [{ toString: () => "alias", tag: "same-object" }];

    target[holder[0]] = holder.pop();

    expect(storedTag).toBe("same-object");
    expect(holder.length).toBe(0);
  });

  test("compound assignment survives a collecting base, key and right-hand side", () => {
    const makeCounter = () => ({ count: 40 });

    const counter = makeCounter();
    counter[{
      toString() {
        churn();
        return "count";
      },
    }] += (() => {
      churn();
      return 2;
    })();

    expect(counter.count).toBe(42);
  });

  test("compound assignment survives a right-hand side that rebinds the target", () => {
    // §13.15.2 step 3 reads the left operand before the right-hand side runs,
    // and the right-hand side then drops the binding's only other reference to
    // it: the old string is reachable from the executor's own temporaries
    // alone while gc() runs. The replacement is empty, so a value that was not
    // rooted across the collection cannot produce the expected result.
    let text = "a".repeat(20);
    text += ((text = ""), churn(), "tail");

    expect(text).toBe("a".repeat(20) + "tail");
  });

  test("an update expression survives a collecting base, key and getter", () => {
    let written = null;
    const makeBox = () => ({
      get counter() {
        churn();
        return 41;
      },
      set counter(next) {
        written = next;
      },
    });

    const previous = makeBox()[(churn(), "counter")]++;

    expect(previous).toBe(41);
    expect(written).toBe(42);
  });

  test("an update expression survives a collecting valueOf", () => {
    const box = {
      amount: {
        valueOf() {
          churn();
          return 7;
        },
      },
    };

    box.amount++;

    expect(box.amount).toBe(8);
  });

  test("strict global assignment keeps young values live when a prototype Proxy has trap collects", () => {
    const orig = Object.getPrototypeOf(globalThis);
    const proxy = new Proxy({}, {
      has(_target, prop) {
        if (prop === "__gocciaGlobalStoreGcTarget") {
          churn();
          return true;
        }
        return false;
      },
    });
    const store = (x) => {
      __gocciaGlobalStoreGcTarget = x;
    };
    const indices = Array.from({ length: 40 }, (_, i) => i);

    Object.setPrototypeOf(globalThis, proxy);
    try {
      for (const i of indices) {
        delete globalThis.__gocciaGlobalStoreGcTarget;
        const obj = { tag: "ok", n: i };
        store(obj);
        expect(globalThis.__gocciaGlobalStoreGcTarget).toBe(obj);
        expect(globalThis.__gocciaGlobalStoreGcTarget.tag).toBe("ok");
        expect(globalThis.__gocciaGlobalStoreGcTarget.n).toBe(i);

        delete globalThis.__gocciaGlobalStoreGcTarget;
        const str = "global-" + i + "-" + "x".repeat(16);
        store(str);
        expect(globalThis.__gocciaGlobalStoreGcTarget).toBe(str);

        delete globalThis.__gocciaGlobalStoreGcTarget;
        const arr = [i, i + 1];
        store(arr);
        expect(globalThis.__gocciaGlobalStoreGcTarget).toBe(arr);
        expect(globalThis.__gocciaGlobalStoreGcTarget[0]).toBe(i);
        expect(globalThis.__gocciaGlobalStoreGcTarget[1]).toBe(i + 1);

        delete globalThis.__gocciaGlobalStoreGcTarget;
        const big = BigInt(i) + (1n << 80n);
        store(big);
        expect(globalThis.__gocciaGlobalStoreGcTarget).toBe(big);

        delete globalThis.__gocciaGlobalStoreGcTarget;
        const fn = () => i;
        store(fn);
        expect(globalThis.__gocciaGlobalStoreGcTarget).toBe(fn);
        expect(globalThis.__gocciaGlobalStoreGcTarget()).toBe(i);
      }
      // Keep the last assigned value live across one more collection.
      churn();
      expect(globalThis.__gocciaGlobalStoreGcTarget()).toBe(39);
    } finally {
      delete globalThis.__gocciaGlobalStoreGcTarget;
      Object.setPrototypeOf(globalThis, orig);
    }
  });

  test("strict global assignment delivers the live value to a prototype Proxy set trap after a collecting has trap", () => {
    const orig = Object.getPrototypeOf(globalThis);
    const indices = Array.from({ length: 40 }, (_, i) => i);

    let proxyReceived = null;
    const setProxy = new Proxy({}, {
      has(_target, prop) {
        if (prop === "__gocciaGlobalProxySetTarget") {
          churn();
          return true;
        }
        return false;
      },
      set(_target, prop, value) {
        if (prop === "__gocciaGlobalProxySetTarget") {
          proxyReceived = value;
          return true;
        }
        return false;
      },
    });
    const storeProxySet = (x) => {
      __gocciaGlobalProxySetTarget = x;
    };

    Object.setPrototypeOf(globalThis, setProxy);
    try {
      for (const i of indices) {
        proxyReceived = null;
        const obj = { tag: "proxy-set", n: i };
        storeProxySet(obj);
        expect(proxyReceived).toBe(obj);
        expect(proxyReceived.tag).toBe("proxy-set");
        expect(proxyReceived.n).toBe(i);
      }
    } finally {
      delete globalThis.__gocciaGlobalProxySetTarget;
      Object.setPrototypeOf(globalThis, orig);
    }
  });

  test("strict global assignment delivers the live value to an inherited setter behind a collecting Proxy has trap", () => {
    const orig = Object.getPrototypeOf(globalThis);
    const indices = Array.from({ length: 40 }, (_, i) => i);

    // Multi-hop prototype chain: globalThis -> holder -> Proxy (has collects) -> base setter.
    let inheritedReceived = null;
    const base = {};
    Object.defineProperty(base, "__gocciaGlobalInheritedSetter", {
      set(value) {
        inheritedReceived = value;
      },
      configurable: true,
    });
    const chainProxy = new Proxy(base, {
      has(target, prop) {
        if (prop === "__gocciaGlobalInheritedSetter") {
          churn();
        }
        return Reflect.has(target, prop);
      },
    });
    const storeInherited = (x) => {
      __gocciaGlobalInheritedSetter = x;
    };

    Object.setPrototypeOf(globalThis, Object.create(chainProxy));
    try {
      for (const i of indices) {
        inheritedReceived = null;
        const obj = { tag: "inherited-setter", n: i };
        storeInherited(obj);
        expect(inheritedReceived).toBe(obj);
        expect(inheritedReceived.tag).toBe("inherited-setter");
        expect(inheritedReceived.n).toBe(i);
      }
    } finally {
      delete globalThis.__gocciaGlobalInheritedSetter;
      Object.setPrototypeOf(globalThis, orig);
    }
  });

  test("strict global assignment delivers the live value to an own setter defined by a collecting Proxy has trap", () => {
    const orig = Object.getPrototypeOf(globalThis);
    const indices = Array.from({ length: 40 }, (_, i) => i);

    let ownSetterReceived = null;
    const definingProxy = new Proxy({}, {
      has(_target, prop) {
        if (prop === "__gocciaGlobalDefinedInHas") {
          churn();
          Object.defineProperty(globalThis, "__gocciaGlobalDefinedInHas", {
            set(value) {
              ownSetterReceived = value;
            },
            configurable: true,
          });
          return true;
        }
        return false;
      },
    });
    const storeDefinedInHas = (x) => {
      __gocciaGlobalDefinedInHas = x;
    };

    Object.setPrototypeOf(globalThis, definingProxy);
    try {
      for (const i of indices) {
        delete globalThis.__gocciaGlobalDefinedInHas;
        ownSetterReceived = null;
        const obj = { tag: "defined-in-has", n: i };
        storeDefinedInHas(obj);
        expect(ownSetterReceived).toBe(obj);
        expect(ownSetterReceived.tag).toBe("defined-in-has");
        expect(ownSetterReceived.n).toBe(i);
      }
    } finally {
      delete globalThis.__gocciaGlobalDefinedInHas;
      Object.setPrototypeOf(globalThis, orig);
    }
  });

  test("strict global assignment throws ReferenceError when a prototype Proxy has trap returns false after collecting", () => {
    const orig = Object.getPrototypeOf(globalThis);
    const indices = Array.from({ length: 40 }, (_, i) => i);
    const proxy = new Proxy({}, {
      has(_target, prop) {
        if (prop === "__gocciaGlobalMissingTarget") {
          churn();
          return false;
        }
        return false;
      },
    });
    const storeMissing = (x) => {
      __gocciaGlobalMissingTarget = x;
    };

    Object.setPrototypeOf(globalThis, proxy);
    try {
      for (const i of indices) {
        expect(() => storeMissing({ n: i })).toThrow(ReferenceError);
      }
    } finally {
      delete globalThis.__gocciaGlobalMissingTarget;
      Object.setPrototypeOf(globalThis, orig);
    }
  });

  test("strict global assignment propagates errors thrown by a prototype Proxy has trap after collecting", () => {
    const orig = Object.getPrototypeOf(globalThis);
    const indices = Array.from({ length: 40 }, (_, i) => i);
    const boom = new RangeError("has trap failed");
    const proxy = new Proxy({}, {
      has(_target, prop) {
        if (prop === "__gocciaGlobalThrowingTarget") {
          churn();
          throw boom;
        }
        return false;
      },
    });
    const storeThrowing = (x) => {
      __gocciaGlobalThrowingTarget = x;
    };

    Object.setPrototypeOf(globalThis, proxy);
    try {
      for (const i of indices) {
        let caught = null;
        try {
          storeThrowing({ n: i });
        } catch (e) {
          caught = e;
        }
        expect(caught).toBe(boom);
      }
    } finally {
      delete globalThis.__gocciaGlobalThrowingTarget;
      Object.setPrototypeOf(globalThis, orig);
    }
  });

  test("strict global assignment keeps young values live when a deferred module namespace on globalThis's prototype collects", () => {
    const orig = Object.getPrototypeOf(globalThis);
    const store = (x) => {
      __gocciaDeferredGlobalStoreTarget = x;
    };

    // Warm up past the default JIT threshold before triggering the one-shot deferred evaluation.
    globalThis.__gocciaDeferredGlobalStoreTarget = 0;
    try {
      for (const i of Array.from({ length: 30 }, (_, n) => n)) {
        store(i);
      }

      delete globalThis.__gocciaDeferredGlobalStoreTarget;
      Object.setPrototypeOf(globalThis, deferredGlobalNs);

      const obj = { tag: "deferred-ns", n: 42 };
      store(obj);
      expect(globalThis.__gocciaDeferredGlobalStoreTarget).toBe(obj);
      expect(globalThis.__gocciaDeferredGlobalStoreTarget.tag).toBe("deferred-ns");
      expect(globalThis.__gocciaDeferredGlobalStoreTarget.n).toBe(42);
      churn();
      expect(globalThis.__gocciaDeferredGlobalStoreTarget).toBe(obj);
      expect(globalThis.__gocciaDeferredGlobalStoreTarget.tag).toBe("deferred-ns");
      expect(globalThis.__gocciaDeferredGlobalStoreTarget.n).toBe(42);
    } finally {
      delete globalThis.__gocciaDeferredGlobalStoreTarget;
      Object.setPrototypeOf(globalThis, orig);
    }
  });

  test("strict global assignment keeps young values live when the second Proxy has trap collects", () => {
    const orig = Object.getPrototypeOf(globalThis);
    const indices = Array.from({ length: 40 }, (_, i) => i);
    let hasCount = 0;
    let received = null;
    const proxy = new Proxy({}, {
      has(_target, prop) {
        if (prop === "__gocciaGlobalSecondHasGC") {
          hasCount += 1;
          if (hasCount % 2 === 0) {
            churn();
          }
          return true;
        }
        return false;
      },
      set(_target, prop, value) {
        if (prop === "__gocciaGlobalSecondHasGC") {
          received = value;
          return true;
        }
        return true;
      },
    });
    const store = (x) => {
      __gocciaGlobalSecondHasGC = x;
    };

    Object.setPrototypeOf(globalThis, proxy);
    try {
      for (const i of indices) {
        received = null;
        const obj = { tag: "second-has-gc", n: i };
        store(obj);
        expect(received).toBe(obj);
        expect(received.tag).toBe("second-has-gc");
        expect(received.n).toBe(i);
      }
      expect(hasCount).toBe(indices.length * 2);
    } finally {
      delete globalThis.__gocciaGlobalSecondHasGC;
      Object.setPrototypeOf(globalThis, orig);
    }
  });
});
