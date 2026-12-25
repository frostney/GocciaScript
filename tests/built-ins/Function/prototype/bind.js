/*---
description: Function.prototype.bind
features: [Function]
---*/

describe("Function.prototype.bind", () => {
  test("returns a bound function", () => {
    const fn = (a, b) => a + b;
    const bound = fn.bind(null, 1);
    expect(typeof bound).toBe("function");
    expect(bound(2)).toBe(3);
  });

  test("binds this value", () => {
    class Obj {
      constructor(x) { this.x = x; }
      getX() { return this.x; }
    }
    const obj = new Obj(42);
    const getX = obj.getX.bind(obj);
    expect(getX()).toBe(42);
  });

  test("accessible via Function.prototype.bind", () => {
    expect(typeof Function.prototype.bind).toBe("function");
  });

  test("has correct name and length", () => {
    expect(Function.prototype.bind.name).toBe("bind");
    expect(Function.prototype.bind.length).toBe(1);
  });

  test("works on class constructors", () => {
    const bnc = Number.bind(null);
    expect(bnc(42)).toBe(42);
    expect(bnc("3.14")).toBe(3.14);

    const bsc = String.bind(null);
    expect(bsc(42)).toBe("42");

    const bbc = Boolean.bind(null);
    expect(bbc(1)).toBe(true);
    expect(bbc(0)).toBe(false);
  });

  test("bound length ignores non-number and inherited target length", () => {
    const foo = () => {};

    Object.defineProperty(foo, "length", { value: undefined });
    expect(foo.bind(null, 1).length).toBe(0);

    Object.defineProperty(foo, "length", { value: "1" });
    expect(foo.bind(null, 1).length).toBe(0);

    const bar = () => {};
    Object.setPrototypeOf(bar, { length: 42 });
    expect(delete bar.length).toBe(true);
    expect(Function.prototype.bind.call(bar, null, 1).length).toBe(0);
  });

  test("bound length is snapshotted at bind time", () => {
    const fn = (a, b, c) => {};
    const bound = fn.bind(null);

    Object.defineProperty(fn, "length", { value: 0, configurable: true });

    expect(bound.length).toBe(3);
  });

  test("bound length snapshots non-number and infinite target lengths", () => {
    const nonNumber = () => {};
    Object.defineProperty(nonNumber, "length", {
      value: undefined,
      configurable: true,
    });
    const nonNumberBound = nonNumber.bind(null);
    Object.defineProperty(nonNumber, "length", { value: 3, configurable: true });
    expect(nonNumberBound.length).toBe(0);

    const infinite = () => {};
    Object.defineProperty(infinite, "length", {
      value: Infinity,
      configurable: true,
    });
    expect(infinite.bind(null, 1).length).toBe(Infinity);
  });

  // the bound length without and with one bound argument
  const boundLengths = (length) => {
    const fn = () => {};
    Object.defineProperty(fn, "length", { value: length });
    return [fn.bind(null).length, fn.bind(null, 1).length];
  };

  test("bound length keeps a target length past 2^63", () => {
    expect(boundLengths(2 ** 53)).toEqual([2 ** 53, 2 ** 53 - 1]);
    expect(boundLengths(2 ** 63)).toEqual([2 ** 63, 2 ** 63]);
    expect(boundLengths(2 ** 64)).toEqual([2 ** 64, 2 ** 64]);
    expect(boundLengths(1e300)).toEqual([1e300, 1e300]);
  });

  test("bound length truncates a fractional target length", () => {
    expect(boundLengths(2.9)).toEqual([2, 1]);
    expect(boundLengths(0.5)).toEqual([0, 0]);
  });

  test("bound length is 0 for a negative or NaN target length", () => {
    expect(boundLengths(-(2 ** 64))).toEqual([0, 0]);
    expect(boundLengths(-Infinity)).toEqual([0, 0]);
    expect(boundLengths(NaN)).toEqual([0, 0]);
  });

  test("bound length normalizes negative zero", () => {
    const negativeZeroLength = () => {};
    Object.defineProperty(negativeZeroLength, "length", {
      value: -0,
      configurable: true,
    });

    const bound = negativeZeroLength.bind(null);

    expect(bound.length).toBe(0);
    expect(Object.is(bound.length, -0)).toBe(false);
  });

  test("bound name is snapshotted at bind time", () => {
    const fn = () => {};
    Object.defineProperty(fn, "name", { value: "before", configurable: true });
    const bound = fn.bind(null);

    Object.defineProperty(fn, "name", { value: "after", configurable: true });

    expect(bound.name).toBe("bound before");
  });

  test("an own bind property is invoked instead of the intrinsic", () => {
    const host = () => "host";
    host.bind = (...args) => `own bind(${args.join(",")})`;

    expect(host.bind("t")).toBe("own bind(t)");
    expect(host.bind("t", 1, 2)).toBe("own bind(t,1,2)");
    expect(Function.prototype.bind.call(host, null)()).toBe("host");
  });

  test("a class static named bind is the class's own method", () => {
    class Registry {
      static bind(name) {
        return `Registry.bind(${name})`;
      }
    }

    expect(Registry.bind("a")).toBe("Registry.bind(a)");
    expect(Registry.bind).not.toBe(Function.prototype.bind);
  });

  describe("BoundFunctionCreate on a Proxy target", () => {
    test("the bound function's prototype is the target's [[GetPrototypeOf]]", () => {
      const bound = new Proxy(class {}, {}).bind(null);
      expect(Object.getPrototypeOf(bound)).toBe(Function.prototype);
      expect(typeof bound.bind).toBe("function");
    });

    test("the getPrototypeOf trap runs exactly once, with the target, and its result is the prototype", () => {
      const proto = { marker: true };
      const calls = [];
      const target = () => {};
      const proxy = new Proxy(target, {
        getPrototypeOf(t) {
          calls.push(t);
          return proto;
        },
      });
      const bound = Function.prototype.bind.call(proxy, null);
      expect(calls.length).toBe(1);
      expect(calls[0]).toBe(target);
      expect(Object.getPrototypeOf(bound)).toBe(proto);
      expect(Object.getPrototypeOf(bound)).toBe(Object.getPrototypeOf(proxy));
    });

    test("a null trap result makes the bound function's prototype null", () => {
      const proxy = new Proxy(() => {}, {
        getPrototypeOf() {
          return null;
        },
      });
      const bound = Function.prototype.bind.call(proxy, null);
      expect(Object.getPrototypeOf(bound)).toBe(null);
    });

    test("the trap runs before the length and name are read", () => {
      const log = [];
      const proxy = new Proxy(() => {}, {
        getPrototypeOf(t) {
          log.push("getPrototypeOf");
          return Reflect.getPrototypeOf(t);
        },
        getOwnPropertyDescriptor(t, key) {
          log.push(`getOwnPropertyDescriptor:${String(key)}`);
          return Reflect.getOwnPropertyDescriptor(t, key);
        },
        get(t, key, receiver) {
          log.push(`get:${String(key)}`);
          return Reflect.get(t, key, receiver);
        },
      });
      Function.prototype.bind.call(proxy, null);
      expect(log[0]).toBe("getPrototypeOf");
      expect(log.filter((entry) => entry === "getPrototypeOf").length).toBe(1);
    });

    test("an abrupt completion from the trap propagates and the length is never read", () => {
      let reads = 0;
      const proxy = new Proxy(() => {}, {
        getPrototypeOf() {
          throw new RangeError("trap");
        },
        get(t, key, receiver) {
          reads += 1;
          return Reflect.get(t, key, receiver);
        },
      });
      expect(() => Function.prototype.bind.call(proxy, null)).toThrow(RangeError);
      expect(reads).toBe(0);
    });

    test("a trap result that is neither an object nor null is a TypeError", () => {
      const proxy = new Proxy(() => {}, {
        getPrototypeOf() {
          return 1;
        },
      });
      expect(() => Function.prototype.bind.call(proxy, null)).toThrow(TypeError);
    });

    test("a revoked proxy throws a TypeError", () => {
      const { proxy, revoke } = Proxy.revocable(() => {}, {});
      revoke();
      expect(() => Function.prototype.bind.call(proxy, null)).toThrow(TypeError);
    });

    test("a target that is not a proxy keeps its own prototype", () => {
      const fn = () => {};
      const proto = Object.create(Function.prototype);
      Object.setPrototypeOf(fn, proto);
      expect(Object.getPrototypeOf(fn.bind(null))).toBe(proto);
      Object.setPrototypeOf(fn, null);
      expect(Object.getPrototypeOf(Function.prototype.bind.call(fn, null))).toBe(null);
    });

    test("a bound function of a bound proxy inherits through the first bound function", () => {
      const proto = Object.create(Function.prototype);
      const proxy = new Proxy(() => {}, {
        getPrototypeOf() {
          return proto;
        },
      });
      const first = Function.prototype.bind.call(proxy, null);
      const second = Function.prototype.bind.call(first, null);
      expect(Object.getPrototypeOf(first)).toBe(proto);
      expect(Object.getPrototypeOf(second)).toBe(proto);
    });
  });

  describe("bound name property semantics and chains", () => {
    test("single bind name has expected descriptor, ownership, and enumeration order", () => {
      const base = () => 1;
      const single = base.bind(null);
      expect(Object.getOwnPropertyDescriptor(single, "name")).toEqual({
        value: "bound base",
        writable: false,
        enumerable: false,
        configurable: true,
      });
      expect(Object.prototype.hasOwnProperty.call(single, "name")).toBe(true);
      expect(Object.hasOwn(single, "name")).toBe(true);
      expect(Object.keys(single)).toEqual([]);
      expect(Reflect.ownKeys(single)).toEqual(["length", "name"]);

      single.extra = 42;
      expect(Object.getOwnPropertyNames(single)).toEqual(["length", "name", "extra"]);
      expect(Reflect.ownKeys(single)).toEqual(["length", "name", "extra"]);
    });

    test("chained bind name has expected descriptor, ownership, and enumeration order", () => {
      const base = () => 1;
      let chained = base;
      for (const _ of Array.from({ length: 40 })) {
        chained = chained.bind(null);
      }
      const expectedName = "bound ".repeat(40) + "base";
      expect(Object.getOwnPropertyDescriptor(chained, "name")).toEqual({
        value: expectedName,
        writable: false,
        enumerable: false,
        configurable: true,
      });
      expect(Object.prototype.hasOwnProperty.call(chained, "name")).toBe(true);
      expect(Object.hasOwn(chained, "name")).toBe(true);
      chained.extra = 99;
      expect(Reflect.ownKeys(chained)).toEqual(["length", "name", "extra"]);
    });

    test("deleting and redefining name preserves property order and isolates other links", () => {
      const base = () => 1;
      let link = base;
      const links = [];
      for (const _ of Array.from({ length: 30 })) {
        link = link.bind(null);
        links.push(link);
      }

      const middle = links[19];
      const child = links[20];
      expect(delete middle.name).toBe(true);
      expect(Object.hasOwn(middle, "name")).toBe(false);
      expect(middle.name).toBe("");
      expect(child.name).toBe("bound ".repeat(21) + "base");
      expect(links[18].name).toBe("bound ".repeat(19) + "base");

      middle.extra = 1;
      Object.defineProperty(middle, "name", { value: "redefined", configurable: true });
      expect(Reflect.ownKeys(middle)).toEqual(["length", "extra", "name"]);
      expect(middle.name).toBe("redefined");
      expect(middle.bind(null).name).toBe("bound redefined");
    });

    test("binding after deleting own name captures the inherited prototype name at bind time", () => {
      const base = () => 1;
      const customProto = Object.create(Function.prototype);
      Object.defineProperty(customProto, "name", {
        value: "inheritedName",
        writable: true,
        configurable: true,
      });
      const withProto = base.bind(null);
      Object.setPrototypeOf(withProto, customProto);
      expect(delete withProto.name).toBe(true);
      const boundInherited = withProto.bind(null);
      customProto.name = "changedLater";
      expect(boundInherited.name).toBe("bound inheritedName");
    });

    test("defineProperty with a partial descriptor preserves a chained bound name", () => {
      const base = () => 1;
      let chained = base;
      for (const _ of Array.from({ length: 30 })) {
        chained = chained.bind(null);
      }
      const expected = "bound ".repeat(30) + "base";

      Object.defineProperty(chained, "name", { writable: true });
      expect(Object.getOwnPropertyDescriptor(chained, "name")).toEqual({
        value: expected,
        writable: true,
        enumerable: false,
        configurable: true,
      });
    });

    test("Object.seal locks configurability and preserves a chained bound name", () => {
      const base = () => 1;
      let chained = base;
      for (const _ of Array.from({ length: 30 })) {
        chained = chained.bind(null);
      }
      const expected = "bound ".repeat(30) + "base";

      Object.seal(chained);
      expect(Object.isSealed(chained)).toBe(true);
      expect(Object.getOwnPropertyDescriptor(chained, "name")).toEqual({
        value: expected,
        writable: false,
        enumerable: false,
        configurable: false,
      });
    });

    test("Object.freeze locks attributes and preserves a chained bound name", () => {
      const base = () => 1;
      let chained = base;
      for (const _ of Array.from({ length: 30 })) {
        chained = chained.bind(null);
      }
      const expected = "bound ".repeat(30) + "base";

      Object.freeze(chained);
      expect(Object.isFrozen(chained)).toBe(true);
      expect(Object.getOwnPropertyDescriptor(chained, "name")).toEqual({
        value: expected,
        writable: false,
        enumerable: false,
        configurable: false,
      });
    });

    test("Object.preventExtensions before reading name preserves a chained bound name", () => {
      const base = () => 1;
      let nonExt = base;
      for (const _ of Array.from({ length: 30 })) {
        nonExt = nonExt.bind(null);
      }
      Object.preventExtensions(nonExt);
      expect(nonExt.name).toBe("bound ".repeat(30) + "base");
    });

    test("redefining name as a getter on a bound link invokes it once at bind time", () => {
      const base = () => 1;
      const getterLink = base.bind(null);
      let getterCalls = 0;
      Object.defineProperty(getterLink, "name", {
        get() {
          getterCalls += 1;
          return "dynamic";
        },
        configurable: true,
      });
      const fromGetter = getterLink.bind(null);
      expect(getterCalls).toBe(1);
      expect(fromGetter.name).toBe("bound dynamic");
      expect(getterCalls).toBe(1);
    });

    test("later mutations to a target or intermediate link name do not change derived bound names", () => {
      const base = () => 1;
      let chained = base;
      const links = [];
      for (const _ of Array.from({ length: 50 })) {
        chained = chained.bind(null);
        links.push(chained);
      }
      Object.defineProperty(base, "name", { value: "mutatedBase", configurable: true });
      Object.defineProperty(links[24], "name", { value: "mutatedMid", configurable: true });

      expect(links[0].name).toBe("bound base");
      expect(links[24].name).toBe("mutatedMid");
      expect(links[25].name).toBe("bound ".repeat(26) + "base");
      expect(links[49].name).toBe("bound ".repeat(50) + "base");
    });

    test("empty and non-string target names produce 'bound '", () => {
      for (const value of ["", 123, null, undefined, {}, true]) {
        const fn = () => 1;
        Object.defineProperty(fn, "name", { value, configurable: true });
        expect(fn.bind(null).name).toBe("bound ");
      }
    });

    test("chaining from an empty target name accumulates 'bound ' prefixes", () => {
      let anon = () => 1;
      Object.defineProperty(anon, "name", { value: "", configurable: true });
      for (const _ of Array.from({ length: 60 })) {
        anon = anon.bind(null);
      }
      expect(anon.name).toBe("bound ".repeat(60));
    });

    test("deep bind chain preserves every link's name and callable behavior", () => {
      let fn = () => 7;
      const checkpoints = [];
      const depth = 1200;
      for (const index of Array.from({ length: depth }, (_, i) => i + 1)) {
        fn = fn.bind(null);
        if (index === 1 || index === 10 || index === 50 || index === 250 || index === 1200) {
          checkpoints.push([index, fn]);
        }
      }
      expect(fn()).toBe(7);
      for (const [count, bound] of checkpoints) {
        const expected = "bound ".repeat(count) + "fn";
        expect(bound.name.length).toBe(expected.length);
        expect(bound.name).toBe(expected);
      }
    });

    test("repeated binds of the same deep link share prefixes without corruption", () => {
      // Depth 42 fills the initial 256-code-unit prepend backing (Start < 6),
      // exercising reallocation + suffix redirect on the first bind and O(1) reuse on the rest.
      for (const depth of [42, 200]) {
        let fn = () => 1;
        for (const _ of Array.from({ length: depth })) {
          fn = fn.bind(null);
        }
        const siblings = [];
        for (const _ of Array.from({ length: 40 })) {
          siblings.push(fn.bind(null));
        }
        const expectedParent = "bound ".repeat(depth) + "fn";
        const expectedChild = "bound " + expectedParent;
        expect(fn.name).toBe(expectedParent);
        for (const sibling of siblings) {
          expect(sibling.name).toBe(expectedChild);
        }
      }
    });

    test("chaining from a long base name preserves the full prefix and suffix past rollover", () => {
      const longBase = "x".repeat(400);
      let longFn = () => 1;
      Object.defineProperty(longFn, "name", { value: longBase, configurable: true });
      for (const _ of Array.from({ length: 60 })) {
        longFn = longFn.bind(null);
      }
      expect(longFn.name).toBe("bound ".repeat(60) + longBase);
    });

    test("binding a target whose name is a slice of an ordinary string never mutates the source", () => {
      const source = "abcdef" + "x".repeat(120);
      const sliceFromOrdinary = source.slice(6);
      const target = () => 1;
      Object.defineProperty(target, "name", { value: sliceFromOrdinary, configurable: true });
      const boundOrdinary = target.bind(null);
      expect(boundOrdinary.name).toBe("bound " + "x".repeat(120));
      expect(source).toBe("abcdef" + "x".repeat(120));
    });

    test("binding a target whose name is an offset slice of a chained bound name never mutates it", () => {
      let chained = () => 1;
      for (const _ of Array.from({ length: 30 })) {
        chained = chained.bind(null);
      }
      const originalChainedName = "bound ".repeat(30) + "chained";
      const offsetSlice = chained.name.slice(2);
      const sliceTarget = () => 1;
      Object.defineProperty(sliceTarget, "name", { value: offsetSlice, configurable: true });
      const boundSlice = sliceTarget.bind(null);
      expect(chained.name).toBe(originalChainedName);
      expect(boundSlice.name).toBe("bound " + originalChainedName.slice(2));
    });
  });

  describe.runIf(typeof Goccia !== "undefined")("bound chain memory", () => {
    test("a 4,000-deep bind chain stays linear in live heap bytes", () => {
      const depth = 4000;
      const steps = Array.from({ length: depth });
      Goccia.gc();
      const before = Goccia.gc.bytesAllocated;
      let fn = () => 1;
      for (const _ of steps) {
        fn = fn.bind(null);
      }
      Goccia.gc();
      const delta = Goccia.gc.bytesAllocated - before;
      // Eager quadratic copying of 4,000 bound names needs ~96 MiB; shared storage stays well under 8 MiB.
      expect(delta).toBeLessThan(8 * 1024 * 1024);
      expect(fn()).toBe(1);
      expect(fn.name.length).toBe(depth * 6 + 2);
    });

    test("repeated binds of the same deep link reuse prefix storage", () => {
      let parent = () => 1;
      for (const _ of Array.from({ length: 2000 })) {
        parent = parent.bind(null);
      }
      const siblings = [];
      const count = 1000;
      const steps = Array.from({ length: count });
      Goccia.gc();
      const before = Goccia.gc.bytesAllocated;
      for (const _ of steps) {
        siblings.push(parent.bind(null));
      }
      Goccia.gc();
      const delta = Goccia.gc.bytesAllocated - before;
      // Copying a 12,000-code-unit name 1,000 times needs ~24 MiB; sharing stays well under 4 MiB.
      expect(delta).toBeLessThan(4 * 1024 * 1024);
      expect(siblings.length).toBe(count);
      expect(siblings[count - 1].name.length).toBe(2001 * 6 + 6);
    });
  });
});
