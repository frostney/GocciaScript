// The names the console prints for an object (its class, its kind and its Symbol.toStringTag) run none of the value's
// code (#3493): no accessor constructor, name or Symbol.toStringTag, no Symbol.hasInstance of a script's own, and no
// Proxy trap. What they print is checked against Node 24 in scripts/test-cli.ts.
import * as namespace from "./helpers/watched-values.js";

// each way the console names a value: as a value, nested, past the depth, and under each specifier that names it
const PRINTS = {
  log: (v) => console.log(v),
  nested: (v) => console.log([v], { v }, [[[[v]]]]),
  error: (v) => console.error(v),
  dir: (v) => console.dir(v),
  "%s": (v) => console.log("%s", v),
  "%o": (v) => console.log("%o", v),
  "%O": (v) => console.log("%O", v),
};

const namedValues = (ran) => {
  const getter = (name, value) => ({ get() { ran.push(name); return value; }, configurable: true });
  const traps = (name) => {
    const handler = {};
    for (const trap of ["get", "set", "has", "deleteProperty", "ownKeys", "getOwnPropertyDescriptor", "defineProperty",
      "getPrototypeOf", "setPrototypeOf", "isExtensible", "preventExtensions", "apply", "construct"]) {
      handler[trap] = () => { ran.push(name + "." + trap); throw new Error(trap); };
    }
    return handler;
  };

  class Plain {}
  class Sub extends Plain {}
  const Anonymous = (() => class {})();
  class NamedByGetter {
    static get name() { ran.push("static name getter"); return "Forged"; }
  }
  class OwnInstanceOf {
    static [Symbol.hasInstance](v) { ran.push("Symbol.hasInstance"); return true; }
  }
  class TaggedByGetter {
    get [Symbol.toStringTag]() { ran.push("Symbol.toStringTag getter"); return "Forged"; }
  }
  class TaggedByData {}
  Object.defineProperty(TaggedByData.prototype, Symbol.toStringTag, { value: "Data" });

  const constructorAccessor = Object.create(Object.defineProperty({}, "constructor", getter("constructor getter", Plain)));
  const constructorProxy = Object.create({ constructor: new Proxy(Plain, traps("constructor proxy")) });
  const prototypeProxy = Object.create(new Proxy({}, traps("prototype proxy")));
  const nullPrototype = Object.create(null);
  const nullTagged = Object.defineProperty(Object.create(null), Symbol.toStringTag, { value: "NP" });
  const nullTagGetter = Object.defineProperty(Object.create(null), Symbol.toStringTag, getter("null-prototype tag", "G"));
  const nullChain = Object.create(Object.create(null, { constructor: getter("null chain constructor", Plain) }));
  const classless = Object.setPrototypeOf(new Plain(), null);
  // an array and a typed array that print as plain objects, their elements among their keys
  const plainArray = Object.setPrototypeOf(Object.defineProperty([1, 2], 0, getter("element getter", 1)), Plain.prototype);
  const plainTyped = Object.setPrototypeOf(new Uint8Array(2), Plain.prototype);
  // a class that extends a proxy, as one that extends a web platform interface does: its traps forward, and record
  // once the values are made (making the class and its instance asks the proxy)
  let armed = false;
  const forwarding = {};
  for (const trap of ["get", "has", "ownKeys", "getOwnPropertyDescriptor", "getPrototypeOf", "construct", "apply"]) {
    forwarding[trap] = (...args) => {
      if (armed) ran.push("superclass proxy." + trap);
      return Reflect[trap](...args);
    };
  }
  class OverProxy extends new Proxy(Plain, forwarding) {}
  const overProxy = new OverProxy();
  const branded = Object.defineProperty(new WeakMap(), "x", { ...getter("weak map accessor", 1), enumerable: true });
  // proxies a script put further up a chain than the first prototype, where %o's prototype properties look for a
  // constructor's name: as an upper prototype's constructor, revoked, as an upper prototype, and as a class's parent
  class UnderProxy { constructor() { this.x = 1; } }
  Object.setPrototypeOf(UnderProxy.prototype, { constructor: new Proxy(class Upper {}, traps("upper constructor proxy")) });
  class UnderRevoked {}
  const revocable = Proxy.revocable(class Gone {}, {});
  revocable.revoke();
  Object.setPrototypeOf(UnderRevoked.prototype, { constructor: revocable.proxy });
  class UnderProxyPrototype {}
  Object.setPrototypeOf(UnderProxyPrototype.prototype, Object.create(new Proxy({}, traps("upper prototype proxy"))));
  class ProxyParent {}
  Object.setPrototypeOf(ProxyParent, new Proxy(class Base {}, traps("parent class proxy")));
  class SubOfProxyParent extends ProxyParent {}

  const promise = Object.defineProperty(Promise.resolve(1), "then", getter("promise.then", () => {}));
  const map = new Map([[1, 2]]);
  const generator = ({ *g() { ran.push("generator body"); yield 1; } }).g();
  const iterators = [map.entries(), map.keys(), new Set([1]).values(), [1, 2][Symbol.iterator](),
    "ab"[Symbol.iterator](), generator];
  for (const it of iterators) Object.defineProperty(it, "next", getter("iterator.next", () => ({ done: true })));

  const values = [
    new Plain(), new Sub(), new Anonymous(), new NamedByGetter(), new OwnInstanceOf(), new TaggedByGetter(),
    new TaggedByData(), constructorAccessor, constructorProxy, prototypeProxy, nullPrototype, nullTagged, nullTagGetter,
    nullChain, classless, promise, new WeakMap([[{}, 1]]), new WeakSet([{}]), new WeakRef({}), ...iterators,
    new Proxy(new Plain(), traps("instance proxy")), new Proxy(class Target {}, traps("class proxy")),
    Object(1), Object("s"), Object(true), Object(1n), Object(Symbol("s")), new ArrayBuffer(2),
    new DataView(new ArrayBuffer(2)), new Uint8Array(2), new Float64Array(1), namespace,
    Object.setPrototypeOf(new Map(), new Proxy(Map.prototype, traps("map prototype proxy"))),
    Object.setPrototypeOf(new Uint8Array(1), null), Object.setPrototypeOf(new Date(0), null),
    plainArray, plainTyped, overProxy, branded, new File([], "f"),
    // built-in kinds whose prototype was replaced, named by their slot
    Object.setPrototypeOf(new WeakSet(), Object.create(null)), Object.setPrototypeOf(new WeakMap(), null),
    Object.setPrototypeOf(new WeakRef({}), Object.create(null)),
    Object.setPrototypeOf(new FinalizationRegistry(() => {}), Object.create(null)),
    Object.setPrototypeOf(new Map([[1, 2]]).keys(), Object.create(null)), Object.setPrototypeOf(new Set([1]).values(), null),
    new UnderProxy(), new UnderRevoked(), new UnderProxyPrototype(), ProxyParent, SubOfProxyParent, new SubOfProxyParent(),
  ];
  armed = true;
  return values;
};

describe("class names run none of the value's code", () => {
  for (const [how, print] of Object.entries(PRINTS)) {
    test(`printed by ${how}, a value's name runs no accessor, Symbol.hasInstance or Proxy trap`, () => {
      const ran = [];
      for (const v of namedValues(ran)) print(v);
      expect(ran).toEqual([]);
    });
  }
});

// (what it prints is pinned in scripts/test-cli.ts; here, that each way of printing it returns)
test("a class whose chain leads back to itself through a proxy names its instance and returns", () => {
  class Looped { constructor() { this.x = 1; } }
  Object.setPrototypeOf(Looped, new Proxy(Looped, {}));
  let printed = 0;
  for (const print of Object.values(PRINTS)) {
    print(new Looped());
    printed++;
  }
  expect(printed).toBe(Object.keys(PRINTS).length);
});

test("an error whose causes run far past the depth prints without walking them all", () => {
  let error = new Error("leaf");
  for (const i of Array(50000).keys()) error = new Error(`e${i}`, { cause: error });
  let printed = 0;
  for (const print of Object.values(PRINTS)) {
    print(error);
    printed++;
  }
  expect(printed).toBe(Object.keys(PRINTS).length);
});

test("a host object's name and form come from its own state, not its prototype's methods", () => {
  const ran = [];
  const url = new URL("https://example.com/a?b=1#c"), params = new URLSearchParams("a=1&b=2");
  const headers = new Headers([["A", "1"], ["b", "2"]]);
  const date = Temporal.PlainDate.from("2026-01-02"), locale = new Intl.Locale("en-GB");
  const watch = (proto, keys) => {
    const saved = [];
    for (const k of keys) {
      const d = Object.getOwnPropertyDescriptor(proto, k);
      if (d === undefined) continue;
      saved.push([k, d]);
      Object.defineProperty(proto, k, {
        get() { ran.push(String(k)); throw new Error(String(k)); },
        configurable: true,
      });
    }
    return () => { for (const [k, d] of saved) Object.defineProperty(proto, k, d); };
  };
  const restores = [
    watch(URL.prototype, ["href", "origin", "protocol", "username", "password", "host", "hostname", "port",
      "pathname", "search", "searchParams", "hash", "toString", "toJSON", "constructor", Symbol.toStringTag]),
    watch(URLSearchParams.prototype, ["entries", "forEach", "keys", "values", "toString", "size", Symbol.iterator,
      "constructor"]),
    watch(Headers.prototype, ["entries", "forEach", "keys", "values", "get", Symbol.iterator, "constructor"]),
    watch(Temporal.PlainDate.prototype, ["toString", "toJSON", "year", "constructor"]),
    watch(Intl.Locale.prototype, ["toString", "baseName", "constructor"]),
  ];
  try {
    for (const v of [url, params, headers, date, locale]) {
      console.log(v);
      console.log([[[[v]]]]);
      console.log("%s %o %O", v, v, v);
    }
  } finally {
    for (const restore of restores) restore();
  }
  expect(ran).toEqual([]);
});

test("a script's replaced reflection functions are not what names a value", () => {
  const ran = [];
  class Plain {}
  const values = [new Plain(), Object.create(null), new Map(), Promise.resolve(1), new WeakMap(),
    new Proxy({}, {}), [1].values(), new URL("https://example.com/"), new Headers([["a", "1"]])];
  const saved = {
    getPrototypeOf: Object.getPrototypeOf, getOwnPropertyDescriptor: Object.getOwnPropertyDescriptor,
    getOwnPropertyNames: Object.getOwnPropertyNames, ownKeys: Reflect.ownKeys,
    reflectGetPrototypeOf: Reflect.getPrototypeOf,
    push: Array.prototype.push, mapGet: Map.prototype.get, mapHas: Map.prototype.has,
  };
  const record = (name, original) => ({ f(...args) { ran.push(name); return Reflect.apply(original, this, args); } }).f;
  try {
    Object.getPrototypeOf = record("Object.getPrototypeOf", saved.getPrototypeOf);
    Object.getOwnPropertyNames = record("Object.getOwnPropertyNames", saved.getOwnPropertyNames);
    Reflect.getPrototypeOf = record("Reflect.getPrototypeOf", saved.reflectGetPrototypeOf);
    Array.prototype.push = record("Array.prototype.push", saved.push);
    Map.prototype.get = record("Map.prototype.get", saved.mapGet);
    Map.prototype.has = record("Map.prototype.has", saved.mapHas);
    Reflect.ownKeys = record("Reflect.ownKeys", saved.ownKeys);
    Object.getOwnPropertyDescriptor = record("Object.getOwnPropertyDescriptor", saved.getOwnPropertyDescriptor);
    for (const v of values) {
      console.log(v);
      console.log("%o", [[[v]]]);
    }
  } finally {
    Object.getOwnPropertyDescriptor = saved.getOwnPropertyDescriptor;
    Reflect.ownKeys = saved.ownKeys;
    Object.getPrototypeOf = saved.getPrototypeOf;
    Object.getOwnPropertyNames = saved.getOwnPropertyNames;
    Reflect.getPrototypeOf = saved.reflectGetPrototypeOf;
    Array.prototype.push = saved.push;
    Map.prototype.get = saved.mapGet;
    Map.prototype.has = saved.mapHas;
  }
  expect(ran).toEqual([]);
});
