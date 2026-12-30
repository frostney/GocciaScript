// Values whose every getter, setter and Proxy trap records that it ran, for the tests that printing runs none of a
// value's code (#2834). watchedValues() returns the values and the list of what ran; each name says where it is.

export const watchedValues = () => {
  const ran = [];
  const getter = (name, value) => ({ get() { ran.push(name); return value; }, enumerable: true, configurable: true });
  const thrower = (name) => ({ get() { ran.push(name); throw new Error(name); }, enumerable: true, configurable: true });
  // a handler with every trap, each recorded and each throwing
  const traps = (name) => {
    const handler = {};
    for (const trap of ["get", "set", "has", "deleteProperty", "ownKeys", "getOwnPropertyDescriptor", "defineProperty",
      "getPrototypeOf", "setPrototypeOf", "isExtensible", "preventExtensions", "apply", "construct"]) {
      handler[trap] = () => { ran.push(name + "." + trap); throw new Error(trap); };
    }
    return handler;
  };

  const accessors = {};
  Object.defineProperty(accessors, "get", getter("accessors.get", 1));
  Object.defineProperty(accessors, "throws", thrower("accessors.throws"));
  Object.defineProperty(accessors, "set", { set(v) { ran.push("accessors.set"); }, enumerable: true });
  Object.defineProperty(accessors, Symbol("s"), getter("accessors[Symbol(s)]", 1));

  const proxy = new Proxy({ a: 1, [Symbol("t")]: 2 }, traps("proxy"));
  const proxyOfProxy = new Proxy(new Proxy({ b: 2 }, traps("inner proxy")), traps("outer proxy"));
  const proxiedArray = new Proxy([1, , 3], traps("proxied array"));
  const proxiedFunction = new Proxy({ f() {} }.f, traps("proxied function"));
  const revocable = Proxy.revocable({}, traps("revoked proxy"));
  revocable.revoke();

  // an object whose prototype is a proxy, and one whose prototype holds accessors of its own
  // (defined, as a write would reach the prototype's set trap)
  const overProxy = Object.create(new Proxy({}, traps("prototype proxy")), { own: { value: 1, enumerable: true } });
  const tagged = Object.create(Object.defineProperties({}, {
    [Symbol.toStringTag]: getter("prototype[Symbol.toStringTag]", "Tag"),
    constructor: getter("prototype.constructor", Object),
  }), { x: { value: 1, enumerable: true }, [Symbol("own")]: { value: 1, enumerable: true } });

  // errors: an accessor name, message, stack and cause, own and inherited, and errors that lie
  const errorParts = new Error("m");
  for (const k of ["name", "message", "stack", "cause"]) Object.defineProperty(errorParts, k, thrower("error." + k));
  const errorProto = Object.create(Error.prototype, {
    name: thrower("error prototype.name"),
    message: thrower("error prototype.message"),
    stack: thrower("error prototype.stack"),
    cause: thrower("error prototype.cause"),
    errors: thrower("error prototype.errors"),
  });
  const inherited = new Error("x");
  Object.setPrototypeOf(inherited, errorProto);
  delete inherited.stack;
  const aggregate = new AggregateError([1], "agg");
  Object.defineProperty(aggregate, "errors", thrower("aggregate.errors"));
  const hiddenErrors = new AggregateError([1], "hidden");
  Object.defineProperty(hiddenErrors, "errors", { ...thrower("aggregate hidden errors"), enumerable: false });
  const proxyCause = new Error("c", { cause: new Proxy({}, traps("cause proxy")) });

  // values with an internal slot and a getter of their own
  const date = new Date(0);
  Object.defineProperty(date, "x", getter("date.x", 1));
  const regexp = /r/g;
  Object.defineProperty(regexp, "source", getter("regexp.source", "forged"));
  Object.defineProperty(regexp, "flags", getter("regexp.flags", "z"));
  Object.defineProperty(regexp, "global", getter("regexp.global", false));
  const boxed = Object(1);
  Object.defineProperty(boxed, "x", getter("boxed.x", 1));

  // a length or size that lies
  const lyingLength = Object.defineProperty([1, 2], "x", getter("array.x", 1));
  const arrayLike = Object.defineProperty({ 0: "a" }, "length", getter("arrayLike.length", 5));
  class LyingSet extends Set {
    get size() { ran.push("set.size"); return 99; }
  }
  class LyingMap extends Map {
    get size() { ran.push("map.size"); return 99; }
  }
  const typed = new Uint8Array(2);
  Object.defineProperty(typed, "x", getter("typed array.x", 1));
  Object.defineProperty(typed, "length", getter("typed array.length", 99));

  // functions: an accessor name, a Symbol.toStringTag getter on the prototype chain, a class whose parent is a proxy
  const fn = { f() {} }.f;
  Object.defineProperty(fn, "name", getter("function.name", "forged"));
  Object.defineProperty(fn, "prop", getter("function.prop", 1));
  const kinded = Object.setPrototypeOf({ g() {} }.g, Object.create(Function.prototype, {
    [Symbol.toStringTag]: getter("function prototype[Symbol.toStringTag]", "AsyncFunction"),
  }));
  class Base { static get name() { ran.push("class.name"); return "Forged"; } }
  const Derived = class extends Base {};
  Object.setPrototypeOf(Derived, new Proxy(Base, traps("class parent proxy")));

  // a getter at an index: an array's, dense and after a hole, an object's and a String object's past its characters
  const indexed = Object.defineProperty([1, 2, 3], 1, getter("array[1]", 2));
  const sparse = Object.defineProperty([1, , 3], 3, getter("sparse array[3]", 4));
  const indexKey = Object.defineProperty({ a: 1 }, 0, getter("object[0]", 1));
  const stringObject = Object.defineProperty(Object("ab"), 5, getter("String object[5]", 1));
  // objects whose layout changed after a getter was added: a property deleted, the object frozen, hundreds of keys
  const deleted = Object.defineProperty({ a: 1, b: 2 }, "g", getter("deleted.g", 1));
  delete deleted.a;
  const frozen = Object.freeze(Object.defineProperty({ a: 1 }, "g", getter("frozen.g", 1)));
  const wide = {};
  for (const i of Array.from({ length: 300 }, (_, k) => k)) wide["k" + i] = i;
  Object.defineProperty(wide, "g", getter("wide.g", 1));
  // a class instance, an object without a prototype, an ArrayBuffer, a DataView and a Promise with a getter each
  class Instance { constructor() { Object.defineProperty(this, "g", getter("instance.g", 1)); } }
  const nullProto = Object.create(null, { g: getter("null prototype.g", 1) });
  const buffer = Object.defineProperty(new ArrayBuffer(2), "g", getter("ArrayBuffer.g", 1));
  const view = Object.defineProperty(new DataView(new ArrayBuffer(2)), "g", getter("DataView.g", 1));
  const promise = Object.defineProperty(Promise.resolve(1), "g", getter("Promise.g", 1));

  const values = [
    accessors, proxy, proxyOfProxy, proxiedArray, proxiedFunction, revocable.proxy, overProxy, tagged, errorParts,
    inherited, aggregate, proxyCause, date, regexp, boxed, lyingLength, arrayLike, new LyingSet([accessors]),
    new LyingMap([[proxy, accessors]]), typed, fn, kinded, Derived, indexed, sparse, indexKey, stringObject, deleted,
    frozen, wide, new Instance(), nullProto, buffer, view, promise, hiddenErrors, Base,
  ];
  // each again inside an object, an array, a Map and a Set, and as a cause, and at the depth where printing stops
  const nested = [{ values }, [values], new Map([[values, values]]), new Set([values]), new Error("n", { cause: values }),
    { a: { b: { c: { d: values } } } }, { a: { b: { c: { d: { e: values } } } } }];
  return { values: [...values, ...nested], ran };
};
