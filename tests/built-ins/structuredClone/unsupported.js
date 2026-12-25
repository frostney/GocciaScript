/*---
description: structuredClone throws DataCloneError for objects it has no serialization for
features: [structuredClone]
---*/

// StructuredSerializeInternal throws for an object with an internal slot it
// has no branch for and for a platform object that is not serializable,
// instead of copying its properties into a plain object. A Proxy throws too,
// even around an array: it is an exotic object and not an Array exotic object.
const expectDataCloneError = (value, message) => {
  let error;
  try {
    structuredClone(value);
  } catch (e) {
    error = e;
  }
  expect(error instanceof DOMException).toBe(true);
  expect(error.name).toBe("DataCloneError");
  if (message !== undefined) expect(error.message).toBe(message);
};

describe("values with no serialization", () => {
  test("a Proxy", () => {
    expectDataCloneError(new Proxy({}, {}));
    expectDataCloneError(new Proxy([], {}));
  });

  test("a Symbol object", () => {
    expectDataCloneError(Object(Symbol("s")));
  });

  test("a Promise", () => {
    expectDataCloneError(Promise.resolve(1));
  });

  test("iterators and generators", () => {
    expectDataCloneError([1].values());
    expectDataCloneError(new Map().entries());
    expectDataCloneError("a".matchAll(/a/g));
    expectDataCloneError([1].values().map((x) => x));
    const generator = { *items() {} }.items();
    expectDataCloneError(generator);
  });

  test("a DisposableStack", () => {
    expectDataCloneError(new DisposableStack());
  });

  test("a Temporal object", () => {
    expectDataCloneError(Temporal.Duration.from({ days: 1 }));
  });

  test("platform objects that are not serializable", () => {
    expectDataCloneError(new URL("http://example.com/"));
    expectDataCloneError(new Headers());
  });

  test("the events' objects", () => {
    expectDataCloneError(new Event("x"));
    expectDataCloneError(new CustomEvent("x", { detail: 1 }));
    expectDataCloneError(new ErrorEvent("error"));
    expectDataCloneError(new AbortController());
    expectDataCloneError(new AbortController().signal);
  });

  test("the encoding classes", () => {
    expectDataCloneError(new TextEncoder());
    expectDataCloneError(new TextDecoder());
  });

  test("URLSearchParams and Response", () => {
    expectDataCloneError(new URLSearchParams("a=1"));
    expectDataCloneError(new Response("x"));
  });

  test("the message names the object by the string Symbol.toStringTag it has or inherits", () => {
    expectDataCloneError(new WeakMap(), "WeakMap object could not be cloned.");
    const tagged = Object.defineProperty(new WeakMap(), Symbol.toStringTag, { value: "Custom" });
    expectDataCloneError(tagged, "Custom object could not be cloned.");
  });

  test("is refused without running a Symbol.toStringTag getter", () => {
    const value = new WeakMap();
    let reads = 0;
    Object.defineProperty(value, Symbol.toStringTag, {
      get() {
        reads++;
        throw new Error("the getter ran");
      },
    });
    expectDataCloneError(value, "Object object could not be cloned.");
    expect(reads).toBe(0);
  });

  test("a Proxy that cannot be called is refused without running a trap, also once it is revoked", () => {
    let calls = 0;
    const trap = () => {
      calls++;
      throw new Error("a trap ran");
    };
    const handler = new Proxy({}, { get: () => trap });
    expectDataCloneError(new Proxy([], handler), "Proxy object could not be cloned.");
    expect(calls).toBe(0);
    const revocable = Proxy.revocable({}, {});
    revocable.revoke();
    expectDataCloneError(revocable.proxy, "Proxy object could not be cloned.");
  });

  test("inside another value", () => {
    expectDataCloneError({ nested: Promise.resolve() });
    expectDataCloneError([new Proxy({}, {})]);
  });
});

// HTML StructuredSerializeInternal: "if IsCallable(value) is true, then throw
// a DataCloneError DOMException", without reading anything of the value. The
// message names a function by an own name that is a string data property, and
// reads no other.
describe("a function is refused without running any of its code", () => {
  const counted = (make) => {
    const counter = { ran: 0 };
    counter.value = make(() => {
      counter.ran++;
    });
    return counter;
  };
  const refusedUnrun = (make, message) => {
    const counter = counted(make);
    expectDataCloneError(counter.value, message);
    expect(counter.ran).toBe(0);
  };

  test("a function whose name getter throws", () => {
    refusedUnrun((hit) => Object.defineProperty(() => 1, "name", { get() { hit(); throw new Error("getter ran"); } }), "function could not be cloned.");
  });

  test("a function whose name getter returns a string", () => {
    refusedUnrun((hit) => Object.defineProperty(() => 1, "name", { get() { hit(); return "g"; } }), "function could not be cloned.");
  });

  test("a class whose static name getter throws", () => {
    refusedUnrun((hit) => class { static get name() { hit(); throw new Error("getter ran"); } }, "function could not be cloned.");
  });

  test("a Proxy of a function whose get trap throws", () => {
    refusedUnrun((hit) => new Proxy(() => 1, { get() { hit(); throw new Error("trap ran"); } }), "function could not be cloned.");
  });

  test("a Proxy of a function whose get trap forwards", () => {
    refusedUnrun((hit) => new Proxy(() => 1, { get(t, k, r) { hit(); return Reflect.get(t, k, r); } }), "function could not be cloned.");
  });

  test("a Proxy of a named function, whose every trap counts, names the target", () => {
    const named = () => 1;
    const traps = ["get", "getOwnPropertyDescriptor", "has", "ownKeys", "getPrototypeOf", "apply"];
    refusedUnrun((hit) => {
      const handler = {};
      for (const trap of traps) handler[trap] = (...args) => { hit(); return Reflect[trap](...args); };
      return new Proxy(new Proxy(named, handler), handler);
    }, "function named could not be cloned.");
  });

  test("a revoked Proxy of a function", () => {
    refusedUnrun(() => {
      const r = Proxy.revocable(() => 1, {});
      r.revoke();
      return r.proxy;
    }, "function could not be cloned.");
  });

  test("a function whose name is a Symbol", () => {
    refusedUnrun(() => Object.defineProperty(() => 1, "name", { value: Symbol("s") }), "function could not be cloned.");
  });

  test("a function whose name is an object with a throwing toString", () => {
    refusedUnrun((hit) => Object.defineProperty(() => 1, "name", { value: { toString() { hit(); throw new Error("toString ran"); } } }), "function could not be cloned.");
  });

  test("a function whose own name was deleted", () => {
    refusedUnrun(() => {
      const f = () => 1;
      delete f.name;
      return f;
    }, "function could not be cloned.");
  });

  test("a function named by a string data property", () => {
    const plain = () => 1;
    expectDataCloneError(plain, "function plain could not be cloned.");
    expectDataCloneError(class Named {}, "function Named could not be cloned.");
    expectDataCloneError(Object.defineProperty(() => 1, "name", { value: "given" }), "function given could not be cloned.");
  });
});

// each value HTML refuses, refused wherever it sits, with no getter, trap or
// conversion of it run
describe("a refused value runs none of its code where it sits", () => {
  const traps = ["get", "set", "has", "deleteProperty", "ownKeys", "getOwnPropertyDescriptor", "defineProperty",
    "getPrototypeOf", "setPrototypeOf", "isExtensible", "preventExtensions", "apply", "construct"];
  const counting = (hit) => {
    const handler = {};
    for (const trap of traps) handler[trap] = (...args) => { hit(); return Reflect[trap](...args); };
    return handler;
  };
  const accessor = (o, key, hit) => Object.defineProperty(o, key, { get() { hit(); return "x"; }, configurable: true });
  const kinds = [
    ["a function with a counting name getter", (hit) => accessor(() => 1, "name", hit)],
    ["a Proxy of a function", (hit) => new Proxy(() => 1, counting(hit))],
    ["a Proxy of a class", (hit) => new Proxy(class K {}, counting(hit))],
    ["a Symbol", () => Symbol("s")],
    ["a Symbol object", (hit) => accessor(Object(Symbol("s")), Symbol.toStringTag, hit)],
    ["a WeakMap", (hit) => accessor(new WeakMap(), Symbol.toStringTag, hit)],
    ["a WeakSet", (hit) => accessor(new WeakSet(), Symbol.toStringTag, hit)],
    ["a WeakRef", (hit) => accessor(new WeakRef({}), Symbol.toStringTag, hit)],
    ["a FinalizationRegistry", (hit) => accessor(new FinalizationRegistry(() => {}), Symbol.toStringTag, hit)],
    ["a Promise", (hit) => accessor(Promise.resolve(1), "then", hit)],
    ["a detached ArrayBuffer", (hit) => {
      const b = new ArrayBuffer(8);
      b.transfer();
      return accessor(b, "byteLength", hit);
    }],
    ["a Proxy of an object", (hit) => new Proxy({ a: 1 }, counting(hit))],
    ["a Proxy of an array", (hit) => new Proxy([1], counting(hit))],
    ["a Proxy of a Map", (hit) => new Proxy(new Map(), counting(hit))],
    ["a Proxy of an Error", (hit) => new Proxy(new Error("m"), counting(hit))],
    ["a revoked Proxy", () => {
      const r = Proxy.revocable([], {});
      r.revoke();
      return r.proxy;
    }],
  ];
  const places = [
    ["at the top", (v) => [v]],
    ["in an object", (v) => [{ k: v }]],
    ["in an array", (v) => [[0, v]]],
    ["as a Map key", (v) => [new Map([[v, 1]])]],
    ["as a Map value", (v) => [new Map([[1, v]])]],
    ["in a Set", (v) => [new Set([1, v])]],
    ["in the transfer list", (v) => [{}, { transfer: [v] }]],
  ];
  for (const [kind, make] of kinds) {
    describe(kind, () => {
      for (const [place, wrap] of places) {
        test(place, () => {
          let ran = 0;
          const args = wrap(make(() => {
            ran++;
          }));
          let error;
          try {
            structuredClone(...args);
          } catch (e) {
            error = e;
          }
          // a Symbol in the transfer list is not an object: Web IDL's sequence<object> conversion refuses it first
          const transferredPrimitive = place === "in the transfer list" && typeof args[1].transfer[0] === "symbol";
          expect(error instanceof (transferredPrimitive ? TypeError : DOMException)).toBe(true);
          if (!transferredPrimitive) expect(error.name).toBe("DataCloneError");
          expect(ran).toBe(0);
        });
      }
    });
  }
});

describe("values that still clone through the property walk", () => {
  test("a class instance and a null-prototype object", () => {
    class Point {
      constructor() {
        this.x = 1;
      }
    }
    expect(structuredClone(new Point())).toEqual({ x: 1 });
    const bare = Object.create(null);
    bare.y = 2;
    expect(structuredClone(bare).y).toBe(2);
  });

  // A DisposableStack is recognized by its class, not by looking its address
  // up in the stacks' side table, which still lists stacks that have been
  // collected.
  test("a plain object allocated after DisposableStacks were collected", () => {
    const makeStacks = () => Array.from({ length: 50 }, () => new DisposableStack()).length;
    makeStacks();
    Goccia.gc();
    const objects = Array.from({ length: 100 }, (_, i) => {
      const bare = Object.create(null);
      bare.i = i;
      return bare;
    });
    expect(structuredClone(objects).map((o) => o.i)).toEqual(objects.map((o) => o.i));
  });

  test("the object Proxy.revocable returns, once its functions are gone", () => {
    const revocable = Proxy.revocable({}, {});
    delete revocable.proxy;
    delete revocable.revoke;
    revocable.x = 1;
    expect(structuredClone(revocable)).toEqual({ x: 1 });
  });

  test("namespace objects without internal slots", () => {
    expect(structuredClone(Math)).toEqual({});
    expect(structuredClone(JSON)).toEqual({});
  });

  // neither has a Blob's bytes: HTML's last step copies each as any other
  // ordinary object
  test("an object that only inherits from Blob.prototype", () => {
    const clone = structuredClone(Object.create(Blob.prototype));
    expect(clone instanceof Blob).toBe(false);
    expect(clone).toEqual({});
  });

  test("an object that only inherits from File.prototype", () => {
    const clone = structuredClone(Object.create(File.prototype));
    expect(clone instanceof File).toBe(false);
    expect(clone).toEqual({});
  });
});

// An interface's prototype object is an ordinary object: the property walk
// reads its own enumerable properties in order, and its members are
// enumerable (Web IDL). A prototype whose first member is an operation reaches
// a function, which has no serialization (DataCloneError); one whose first
// member is an attribute calls its getter on the prototype object, which is not
// a platform object, and the getter's TypeError propagates.
describe("an interface prototype object, whose members are enumerable", () => {
  test("EventTarget.prototype throws DataCloneError", () => {
    expectDataCloneError(EventTarget.prototype);
  });

  test("Event.prototype throws the TypeError of its first attribute's getter", () => {
    expect(() => structuredClone(Event.prototype)).toThrow(TypeError);
  });

  test("AbortSignal.prototype throws the TypeError of its first attribute's getter", () => {
    expect(() => structuredClone(AbortSignal.prototype)).toThrow(TypeError);
  });
});
