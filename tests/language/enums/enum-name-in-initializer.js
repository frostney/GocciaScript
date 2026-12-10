/*---
description: Inside an enum member's initializer the enum's name refers to the enum being declared, whose defined members are already read-only
features: [enum-declaration]
---*/

describe("the enum's name inside an initializer", () => {
  test("is the enum the declaration makes", () => {
    let saved;
    enum E { A = (saved = E, 1) }

    expect(saved).toBe(E);
  });

  test("a closure that captures it and is called after the declaration returns the finished enum", () => {
    let read;
    enum E { A = (read = () => E, 1) }

    expect(read()).toBe(E);
    expect([...read()]).toEqual([["A", 1]]);
  });

  test("a reference an initializer keeps is frozen once the declaration ends", () => {
    let saved;
    enum E { A = (saved = E, 1) }

    expect(Object.isFrozen(saved)).toBe(true);
    expect(typeof saved[Symbol.iterator]).toBe("function");
  });

  test("has a null prototype", () => {
    let proto;
    enum E { A = (proto = Object.getPrototypeOf(E), 1) }

    expect(proto).toBe(null);
  });

  test("finds no property of Object.prototype", () => {
    enum E { A = typeof E.toString }

    expect([...E]).toEqual([["A", "undefined"]]);
  });

  test("has no property that Object.prototype gains", () => {
    Object.prototype.enumInheritedName = 5;
    try {
      let seen;
      enum E { A = (seen = ["enumInheritedName" in E, E.enumInheritedName], 1) }

      expect(seen).toEqual([false, undefined]);
    } finally {
      delete Object.prototype.enumInheritedName;
    }
  });

  test("converts to no primitive, having no toString or valueOf", () => {
    expect(() => {
      enum E { A = String(E) }
    }).toThrow(TypeError);
  });

  test("is extensible until the declaration ends", () => {
    let extensible;
    enum E { A = (extensible = Object.isExtensible(E), 1) }

    expect(extensible).toBe(true);
    expect(Object.isExtensible(E)).toBe(false);
  });

  test("has no Symbol.iterator yet, so spreading it throws", () => {
    expect(() => {
      enum E { A = 1, B = ([...E], 2) }
    }).toThrow(TypeError);
  });

  test("lists the members defined so far as its own keys", () => {
    let keys;
    enum E { A = 1, B = (keys = Object.keys(E), 2) }

    expect(keys).toEqual(["A"]);
  });

  test("copies the members defined so far in an object spread", () => {
    let copy;
    enum E { A = 1, B = (copy = { ...E }, 2) }

    expect(copy).toEqual({ A: 1 });
  });

  test("lists integer-like member names first among its own keys, as any object does", () => {
    let names;
    enum E { b = 1, "10" = 2, C = (names = Object.getOwnPropertyNames(E), 3) }

    expect(names).toEqual(["10", "b"]);
  });

  test("is a different enum each time a declaration in a loop is evaluated", () => {
    const made = [];
    const saved = [];
    for (const i of [0, 1, 2]) {
      enum E { A = (saved.push(E), i) }
      made.push(E);
    }

    expect(made[0]).not.toBe(made[1]);
    expect(saved).toEqual(made);
    expect(made.map((e) => e.A)).toEqual([0, 1, 2]);
  });

  test("is a different enum each time a declaration in a function is evaluated", () => {
    const make = (n) => {
      let saved;
      enum E { A = (saved = E, n) }
      return [E, saved];
    };
    const [first, firstSaved] = make(1);
    const [second, secondSaved] = make(2);

    expect(first).not.toBe(second);
    expect(firstSaved).toBe(first);
    expect(secondSaved).toBe(second);
  });
});

describe("a member a later initializer reaches through the enum's name", () => {
  test("is read-only once defined", () => {
    let descriptor;
    enum E { A = 1, B = (descriptor = Object.getOwnPropertyDescriptor(E, "A"), 2) }

    expect(descriptor).toEqual({ value: 1, writable: false, enumerable: true, configurable: false });
  });

  test("cannot be assigned", () => {
    expect(() => {
      enum E { A = 1, B = (E.A = 5, 2) }
    }).toThrow(TypeError);
  });

  test("cannot be deleted, and stays", () => {
    let read;

    expect(() => {
      enum E { A = (read = () => E, 1), B = (delete E.A, 2) }
    }).toThrow(TypeError);
    expect(read().A).toBe(1);
  });

  test("cannot be redefined as an accessor", () => {
    let calls = 0;

    expect(() => {
      enum E {
        A = 1,
        B = (Object.defineProperty(E, "A", { get() { calls++; return 7; }, enumerable: true, configurable: true }), 2),
      }
    }).toThrow(new TypeError("Cannot redefine property: A"));
    expect(calls).toBe(0);
  });

  test("cannot be redefined with another value", () => {
    expect(() => {
      enum E { A = 1, B = (Object.defineProperty(E, "A", { value: 7 }), 2) }
    }).toThrow(new TypeError("Cannot redefine property: A"));
  });

  test("can be defined again as exactly the property it is", () => {
    enum E {
      A = 1,
      B = (Object.defineProperty(E, "A", { value: 1, writable: false, enumerable: true, configurable: false }), 2),
    }

    expect([...E]).toEqual([["A", 1], ["B", 2]]);
  });

  test("named __proto__ cannot be assigned", () => {
    expect(() => {
      enum E { __proto__ = 1, B = (E.__proto__ = 2, 2) }
    }).toThrow(TypeError);
  });

  test("stays read-only on the object a closure keeps when a later initializer throws", () => {
    let read;
    try {
      enum E { A = (read = () => E, 1), B = (() => { throw new Error("stop"); })() }
    } catch {}
    const unfinished = read();

    expect(Object.getOwnPropertyDescriptor(unfinished, "A")).toEqual({
      value: 1,
      writable: false,
      enumerable: true,
      configurable: false,
    });
    expect(Object.getPrototypeOf(unfinished)).toBe(null);
    expect(Object.isExtensible(unfinished)).toBe(true);
    expect(unfinished[Symbol.iterator]).toBe(undefined);
  });

  test("leaves the declaration's binding uninitialized when a later initializer throws", () => {
    let read;
    try {
      {
        read = () => E;
        enum E { A = 1, B = (() => { throw new Error("stop"); })() }
      }
    } catch {}

    expect(() => read()).toThrow(ReferenceError);
  });
});

describe("a later member's name an initializer uses through the enum's name", () => {
  test("assigned before its member is defined, is the member once defined", () => {
    enum E { A = (E.B = 5, 1), B = 2 }

    expect([...E]).toEqual([["A", 1], ["B", 2]]);
    expect(Object.getOwnPropertyDescriptor(E, "B")).toEqual({
      value: 2,
      writable: false,
      enumerable: true,
      configurable: false,
    });
  });

  test("deleted before its member is defined, is the member once defined", () => {
    let deleted;
    enum E { A = (deleted = delete E.B, 1), B = 2 }

    expect(deleted).toBe(true);
    expect([...E]).toEqual([["A", 1], ["B", 2]]);
  });

  test("defined as a configurable data property, is replaced by the member", () => {
    enum E {
      A = (Object.defineProperty(E, "B", { value: 9, writable: true, enumerable: false, configurable: true }), 1),
      B = 2,
    }

    expect(Object.getOwnPropertyDescriptor(E, "B")).toEqual({
      value: 2,
      writable: false,
      enumerable: true,
      configurable: false,
    });
  });

  test("defined as a configurable accessor, is replaced by the member without calling it", () => {
    let calls = 0;
    enum E { A = (Object.defineProperty(E, "B", { get() { calls++; return 9; }, configurable: true }), 1), B = 2 }

    expect([...E]).toEqual([["A", 1], ["B", 2]]);
    expect(calls).toBe(0);
  });

  test("defined as a non-configurable accessor, refuses the member", () => {
    expect(() => {
      enum E { A = (Object.defineProperty(E, "B", { get() { return 9; } }), 1), B = 2 }
    }).toThrow(new TypeError("Cannot redefine property: B"));
  });

  test("defined as a non-configurable data property that is not enumerable, refuses the member even with its value", () => {
    expect(() => {
      enum E { A = (Object.defineProperty(E, "B", { value: 2, writable: true }), 1), B = 2 }
    }).toThrow(new TypeError("Cannot redefine property: B"));
  });

  test("defined as a non-configurable, read-only data property of another value, refuses the member", () => {
    expect(() => {
      enum E { A = (Object.defineProperty(E, "B", { value: 9, enumerable: true }), 1), B = 2 }
    }).toThrow(new TypeError("Cannot redefine property: B"));
  });

  test("defined as a non-configurable data property that is enumerable and still writable, becomes the read-only member", () => {
    enum E {
      A = (Object.defineProperty(E, "B", { value: 9, writable: true, enumerable: true }), 1),
      B = 2,
    }

    expect(Object.getOwnPropertyDescriptor(E, "B")).toEqual({
      value: 2,
      writable: false,
      enumerable: true,
      configurable: false,
    });
    expect([...E]).toEqual([["A", 1], ["B", 2]]);
  });

  test("defined as exactly the member it will be, is the member", () => {
    enum E { A = (Object.defineProperty(E, "B", { value: 2, enumerable: true }), 1), B = 2 }

    expect([...E]).toEqual([["A", 1], ["B", 2]]);
  });
});

describe("a property an initializer adds through the enum's name", () => {
  test("is no member", () => {
    enum E { A = (E.Z = 9, 1) }

    expect([...E]).toEqual([["A", 1]]);
  });

  test("stays an own property of the enum", () => {
    enum E { A = (E.Z = 9, 1), B = 2 }

    expect(Object.getOwnPropertyNames(E)).toEqual(["Z", "A", "B"]);
    expect(Object.getOwnPropertyDescriptor(E, "Z")).toEqual({
      value: 9,
      writable: true,
      enumerable: true,
      configurable: true,
    });
  });

  test("leaves the finished enum not extensible but not frozen", () => {
    enum E { A = (E.Z = 9, 1) }

    expect(Object.isExtensible(E)).toBe(false);
    expect(Object.isFrozen(E)).toBe(false);
  });

  test("defined neither writable nor configurable, stays and leaves the finished enum frozen", () => {
    enum E { A = (Object.defineProperty(E, "Z", { value: 9 }), 1) }

    expect(Object.hasOwn(E, "Z")).toBe(true);
    expect(Object.isFrozen(E)).toBe(true);
  });

  test("named __proto__ is an own property, since the enum has no __proto__ accessor to reach", () => {
    enum E { A = (E.__proto__ = { x: 1 }, 1) }

    expect(Object.getPrototypeOf(E)).toBe(null);
    expect(Object.getOwnPropertyNames(E)).toEqual(["__proto__", "A"]);
  });

  test("can be deleted by a later initializer", () => {
    let deleted;
    enum E { A = (E.Z = 9, 1), B = (deleted = delete E.Z, 2) }

    expect(deleted).toBe(true);
    expect(Object.getOwnPropertyNames(E)).toEqual(["A", "B"]);
  });

  test("named Symbol.iterator is replaced by the enum's iterator", () => {
    enum E { A = (E[Symbol.iterator] = ({ *g() { yield 1; } }).g, 1) }

    expect([...E]).toEqual([["A", 1]]);
    expect(Object.getOwnPropertyDescriptor(E, Symbol.iterator).enumerable).toBe(false);
  });

  test("named Symbol.iterator and non-configurable refuses the enum's iterator", () => {
    expect(() => {
      enum E { A = (Object.defineProperty(E, Symbol.iterator, { value: ({ *g() { yield 1; } }).g }), 1) }
    }).toThrow(TypeError);
  });

  test("named Symbol.toStringTag and configurable is replaced by the enum's name", () => {
    enum E { A = (Object.defineProperty(E, Symbol.toStringTag, { value: "X", configurable: true }), 1) }

    expect(Object.prototype.toString.call(E)).toBe("[object E]");
  });

  test("named Symbol.toStringTag and non-configurable refuses the enum's name", () => {
    expect(() => {
      enum E { A = (Object.defineProperty(E, Symbol.toStringTag, { value: "X" }), 1) }
    }).toThrow(TypeError);
  });
});

describe("an initializer that changes the enum's integrity or prototype", () => {
  test("freezing it refuses the next member", () => {
    expect(() => {
      enum E { A = (Object.freeze(E), 1), B = 2 }
    }).toThrow(new TypeError("Cannot define property A, object is not extensible"));
  });

  test("sealing it refuses the next member", () => {
    expect(() => {
      enum E { A = 1, B = (Object.seal(E), 2), C = 3 }
    }).toThrow(new TypeError("Cannot define property B, object is not extensible"));
  });

  test("preventing extensions refuses the next member", () => {
    expect(() => {
      enum E { A = 1, B = (Object.preventExtensions(E), 2), C = 3 }
    }).toThrow(new TypeError("Cannot define property B, object is not extensible"));
  });

  test("preventing extensions does not refuse a member the enum already has a property for", () => {
    let seen;
    expect(() => {
      enum E {
        A = (E.A = 9, Object.preventExtensions(E), 1),
        B = (seen = Object.getOwnPropertyDescriptor(E, "A"), 2),
      }
    }).toThrow(new TypeError("Cannot define property B, object is not extensible"));
    expect(seen).toEqual({ value: 1, writable: false, enumerable: true, configurable: false });
  });

  test("sees the enum as neither frozen nor sealed while it is still extensible", () => {
    let seen;
    enum E { A = 1, B = (seen = [Object.isFrozen(E), Object.isSealed(E)], 2) }

    expect(seen).toEqual([false, false]);
  });

  test("setting its prototype to null changes nothing", () => {
    enum E { A = (Object.setPrototypeOf(E, null), 1) }

    expect(Object.getPrototypeOf(E)).toBe(null);
    expect([...E]).toEqual([["A", 1]]);
  });

  test("setting its prototype to an object leaves that prototype on the finished enum, as the desugaring does", () => {
    const proto = { inherited: 1 };
    enum E { A = (Object.setPrototypeOf(E, proto), 1) }

    expect(Object.getPrototypeOf(E)).toBe(proto);
    expect(E.inherited).toBe(1);
  });
});

describe("an enum declaration evaluated many times", () => {
  test("defines each member read-only on the enum its name refers to every time", () => {
    const make = () => {
      let saved;
      let descriptor;
      enum E { A = (saved = E, 1), B = (descriptor = Object.getOwnPropertyDescriptor(E, "A"), 2) }
      return [E, saved, descriptor];
    };
    const made = Array.from({ length: 5000 }, () => make());
    const [last, lastSaved, lastDescriptor] = made[made.length - 1];

    expect(lastSaved).toBe(last);
    expect(lastDescriptor).toEqual({ value: 1, writable: false, enumerable: true, configurable: false });
    expect(Object.getOwnPropertyDescriptor(last, "B")).toEqual({
      value: 2,
      writable: false,
      enumerable: true,
      configurable: false,
    });
    expect([...last]).toEqual([["A", 1], ["B", 2]]);
  });

  test("still refuses an assignment to an earlier member through the enum's name", () => {
    const make = (assign) => {
      enum E { A = 1, B = (assign ? (E.A = 5) : 0, 2) }
      return E;
    };
    const made = Array.from({ length: 5000 }, () => make(false));

    expect([...made[made.length - 1]]).toEqual([["A", 1], ["B", 2]]);
    expect(() => make(true)).toThrow(TypeError);
  });

  test("still refuses a member over a non-configurable property an initializer made of its name", () => {
    const make = (block) => {
      enum E { A = (block ? Object.defineProperty(E, "B", { value: 9 }) : 0, 1), B = 2 }
      return E;
    };
    const made = Array.from({ length: 5000 }, () => make(false));

    expect([...made[made.length - 1]]).toEqual([["A", 1], ["B", 2]]);
    expect(() => make(true)).toThrow(TypeError);
  });

  test("still makes a member read-only over a configurable property an initializer made of its name", () => {
    const make = (assign) => {
      enum E { A = (assign ? (E.B = 9) : 0, 1), B = 2 }
      return E;
    };
    Array.from({ length: 5000 }, () => make(false));
    const E = make(true);

    expect(Object.getOwnPropertyDescriptor(E, "B")).toEqual({
      value: 2,
      writable: false,
      enumerable: true,
      configurable: false,
    });
  });

  test("still gives the enum a null prototype while its initializers run", () => {
    const make = () => {
      let proto;
      enum E { A = (proto = Object.getPrototypeOf(E), 1) }
      return proto;
    };
    const protos = Array.from({ length: 5000 }, () => make());

    expect(protos.every((p) => p === null)).toBe(true);
  });
});

describe("an enum that an initializer made the prototype of another object", () => {
  test("refuses an assignment to that object under a member's name once the member is defined, also after evaluations that made no such object", () => {
    const assignC = (o) => { o.c = 2; };
    const run = (asPrototype) => {
      let child = null;
      let caught = "nothing";
      enum E {
        a = 1,
        c = (asPrototype ? (assignC(Object.create(E)), child = Object.create(E)) : 0, 3),
        d = ((() => { try { if (asPrototype) assignC(child); } catch (e) { caught = e.constructor.name; } })(), 4),
      }
      return asPrototype ? [caught, Object.hasOwn(child, "c"), child.c] : null;
    };
    const results = [false, true, false, true, true, false, true].map((asPrototype) => run(asPrototype));

    expect(results.filter((result) => result !== null)).toEqual(
      Array.from({ length: 4 }, () => ["TypeError", false, 3]),
    );
  });
});
