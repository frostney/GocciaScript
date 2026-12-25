/*---
description: The testing prelude's expect, its matchers and asymmetric matchers, mocks and test.each look up nothing a script can replace on the values they compare
features: [Goccia]
---*/

import { expectClean, installTripwire, withPrototypeAdditions } from "./helpers/tripwire.js";

const wire = installTripwire();
afterAll(() => wire.uninstall());

// the matcher methods are the test framework's own objects, not intrinsics: calling them is not a lookup the
// tripwire records, but whatever they call on the realm's intrinsics is
const watched = (f) => expectClean(wire.watch(f));
// what the matchers read from the values they compare, as data: a strict comparison's constructors, an error's name
// and message, a RegExp's source, flags and test (a pattern compared, or a user's pattern a matcher runs)
// a constructor's name and a value's Symbol.toStringTag, which messages and snapshots print
const VALUE_READS = /\.prototype\.(constructor|name|message)$|^RegExp\.prototype\.|\.name$|\[Symbol\.toStringTag\]$/;
const valueChecked = (f) => {
  const r = wire.watch(f);
  if (r.threw) throw r.error;
  return r.hits.filter((h) => !VALUE_READS.test(h));
};
const TypeErrorCtor = TypeError, NumberCtor = Number, RangeErrorCtor = RangeError, ErrorCtor = Error, PromiseCtor = Promise;
// f's result, with the named properties of target set to the values given while it runs (until its Promise settles,
// when it returns one), then put back as they were (deleted when they were absent)
const withProperties = (target, values, f) => {
  const saved = Object.keys(values).map((key) => [key, Object.getOwnPropertyDescriptor(target, key)]);
  const restore = () => {
    for (const [key, descriptor] of saved) {
      if (descriptor === undefined) delete target[key];
      else Object.defineProperty(target, key, descriptor);
    }
  };
  for (const [key, value] of Object.entries(values))
    Object.defineProperty(target, key, { value, writable: true, enumerable: true, configurable: true });
  let result;
  try {
    result = f();
  } catch (e) {
    restore();
    throw e;
  }
  if (result instanceof PromiseCtor) return result.finally(restore);
  restore();
  return result;
};

// the other tests filter RegExp.prototype reads out (a strict comparison reads constructor); toEqual reads none
test("toEqual compares RegExps without reading a RegExp.prototype member", () => {
  const left = /a/g, right = /a/g, other = /a/i;
  watched(() => {
    expect(left).toEqual(right);
    expect(left).not.toEqual(other);
  });
});

test("the equality and value matchers", () => {
  const values = {
    map: new Map([[1, { a: [1, 2] }]]), set: new Set([1, "x"]), date: new Date(0), re: /a/g, err: new TypeError("t"),
    nested: { a: [1, { b: 2 }], s: Symbol.for("k") }, typed: new Uint8Array([1, 2]), str: "hello world",
    numObj: new Number(1), boolObj: new Boolean(true), strObj: new String("a"),
    buf: new Uint8Array([1, 2]).buffer, view: new DataView(new Uint8Array([1, 2]).buffer),
    url: new URL("https://a.example/"),
  };
  const twin = {
    map: new Map([[1, { a: [1, 2] }]]), set: new Set(["x", 1]), date: new Date(0), re: /a/g, err: new TypeError("t"),
    nested: { a: [1, { b: 2 }], s: Symbol.for("k") }, typed: new Uint8Array([1, 2]), str: "hello world",
    numObj: new Number(1), boolObj: new Boolean(true), strObj: new String("a"),
    buf: new Uint8Array([1, 2]).buffer, view: new DataView(new Uint8Array([1, 2]).buffer),
    url: new URL("https://a.example/"),
  };
  const partialShape = {
    nested: { a: [1, { b: 2 }] },
    map: new Map([[1, { a: [1, 2] }]]),
    set: new Set(["x", 1]),
  };
  const setActual = new Set([{ a: 1, b: 2 }]);
  const setShape = new Set([{ a: 1 }]);
  const mapActual = new Map([[{ k: 1, extra: 2 }, { a: 1, b: 2 }]]);
  const mapShape = new Map([[{ k: 1 }, { a: 1 }]]);
  const cyclicA = { v: 1, extra: 2 };
  cyclicA.self = cyclicA;
  const cyclicB = { v: 1 };
  cyclicB.self = cyclicB;
  // an expected Date and String object compare in full under toMatchObject
  const fullShape = { date: new Date(0), strObj: new String("a") };
  expect(valueChecked(() => {
    expect(values).toEqual(twin);
    expect(values).toStrictEqual(twin);
    expect(values).toMatchObject(partialShape);
    expect(setActual).toMatchObject(setShape);
    expect(mapActual).toMatchObject(mapShape);
    expect(cyclicA).not.toMatchObject(cyclicB);
    expect(values).toMatchObject(fullShape);
    expect(values.str).toMatch("world");
    expect(values.str).toContain("lo w");
    expect([1, 2, 3]).toContain(2);
    expect([{ a: 1 }]).toContainEqual({ a: 1 });
    expect(values.nested).toHaveProperty("a.1.b", 2);
    expect(values.nested).toHaveProperty(["a", 0]);
    expect([1, 2]).toHaveLength(2);
    expect(0.1 + 0.2).toBeCloseTo(0.3);
    expect(1).toBeOneOf([1, 2]);
    expect(2).toSatisfy((x) => x > 1);
    expect(values.err).toBeInstanceOf(TypeErrorCtor);
    expect(NaN).toBeNaN();
    expect(1).toBeGreaterThan(0);
    expect(1).toBeLessThanOrEqual(1);
    expect(null).toBeNull();
    expect(undefined).toBeUndefined();
    expect(1).toBeDefined();
    expect(0).toBeFalsy();
    expect(1).toBeTruthy();
    expect({ a: 1, b: "x" }).toEqual({ a: expect.any(NumberCtor), b: expect.stringContaining("x") });
    expect([1, 2, 3]).toEqual(expect.arrayContaining([3, 1]));
    expect({ a: 1, b: 2 }).toEqual(expect.objectContaining({ a: 1 }));
    expect("abc").toEqual(expect.stringMatching(/b/));
    expect({ a: 1 }).not.toEqual({ a: 2 });
  })).toEqual([]);
});

test("toThrow, snapshots, mocks and expect.extend", () => {
  const mockFn = typeof vi === "object" ? vi.fn : mock;
  const snapshotValue = { a: [1, new Map([["k", new Set([1])]])] };
  expect(valueChecked(() => {
    expect(() => { throw new RangeErrorCtor("bad thing"); }).toThrow(RangeErrorCtor);
    expect(() => { throw new ErrorCtor("bad thing"); }).toThrow("thing");
    expect(snapshotValue).toMatchInlineSnapshot(`
      {
        "a": [
          1,
          Map {
            "k" => Set {
              1,
            },
          },
        ],
      }
    `);
    const fn = mockFn((x) => x * 2);
    fn.mockImplementationOnce((x) => x);
    fn(1);
    fn(2);
    expect(fn).toHaveBeenCalled();
    expect(fn).toHaveBeenCalledTimes(2);
    expect(fn).toHaveBeenCalledWith(2);
    expect(fn).toHaveBeenNthCalledWith(1, 1);
    expect(fn).toHaveBeenLastCalledWith(2);
    expect(fn).toHaveReturnedWith(4);
    expect(fn).toHaveReturnedTimes(2);
    expect(fn).toHaveLastReturnedWith(4);
    expect(fn).toHaveNthReturnedWith(1, 1);
    expect.extend({ toBeTwo(actual) { return { pass: actual === 2, message: () => "not two" }; } });
    expect(2).toBeTwo();
  })).toEqual([]);
});

// a matcher added with expect.extend, its asymmetric form, and the equals and testers it is given
let extendContext;
expect.extend({
  toBeEvenValue(actual) { return { pass: actual % 2 === 0, message: () => "odd" }; },
  toKeepExtendContext() { extendContext = this; return { pass: true, message: () => "kept" }; },
});
expect(1).toKeepExtendContext();
// the values first, then every case in one function, so that running them looks up nothing (building the values
// asks the constructors, and a loop over a list would ask Array.prototype)
const extendCases = () => {
  const even = expect.toBeEvenValue(), odd = expect.not.toBeEvenValue();
  const evenOne = expect.toBeEvenValue(1), evenOneAgain = expect.toBeEvenValue(1), evenList = expect.arrayContaining([even]);
  const { equals } = extendContext;
  const { iterableEquality, subsetEquality } = extendContext.utils;
  const mod10 = (a, b) => (typeof a === "number" && typeof b === "number" ? a % 10 === b % 10 : undefined);
  const v = {
    setEven: new Set([4]), setMatcher: new Set([even]), mapOdd: new Map([["k", 3]]), mapMatcher: new Map([["k", odd]]),
    setA: new Set([1, { a: [1] }]), setB: new Set([{ a: [1] }, 1]), mapA: new Map([[1, { a: 1 }]]), mapB: new Map([[1, { a: 1 }]]),
    strA: new String("ab"), strB: new String("ab"), taA: new Uint8Array([1, 2]), taB: new Uint8Array([1, 2]),
    shapeSetA: new Set([{ a: 1, b: 2 }]), shapeSetB: new Set([{ a: 1 }]), errA: new TypeError("t"), errB: new TypeError("t"),
    dated: { d: new Date(0), r: /a/g }, datedTwin: { d: new Date(0), r: /a/g },
  };
  const testers = { iter: [iterableEquality], subset: [subsetEquality], both: [iterableEquality, subsetEquality], mod: [mod10], none: [] };
  return () => {
    expect({ n: 4, m: 3 }).toEqual({ n: even, m: odd });
    expect({ n: 4 }).toStrictEqual({ n: even });
    expect({ n: 4, m: 3 }).toMatchObject({ n: even });
    expect(v.setEven).toEqual(v.setMatcher);
    expect(v.mapOdd).toEqual(v.mapMatcher);
    expect([2]).toEqual(evenList);
    expect({ n: evenOne }).toEqual({ n: evenOneAgain });
    expect(`${odd} ${even.toAsymmetricMatcher()}`).toBe("not.toBeEvenValue toBeEvenValue<>");
    expect(equals({ k: undefined }, {}, testers.none, true)).toBe(false);
    expect(equals([, 1], [undefined, 1], testers.none, true)).toBe(false);
    expect(equals(v.setA, v.setB, testers.iter)).toBe(true);
    expect(equals(v.mapA, v.mapB, testers.iter)).toBe(true);
    expect(equals(v.strA, v.strB, testers.iter)).toBe(true);
    expect(equals(v.taA, v.taB, testers.iter)).toBe(true);
    expect(equals({ a: { x: 1, y: 2 } }, { a: { x: 1 } }, testers.subset)).toBe(true);
    expect(equals(v.shapeSetA, v.shapeSetB, testers.both)).toBe(true);
    expect(equals({ a: 1, b: [12] }, { a: 11, b: [2] }, testers.mod)).toBe(true);
    expect(equals(v.errA, v.errB)).toBe(true);
    expect(equals(v.dated, v.datedTwin)).toBe(true);
  };
};

test("expect.extend's asymmetric form, and the equals and testers it is given", () => {
  expect(valueChecked(extendCases())).toEqual([]);
});

test("expect.extend's asymmetric form, and the equals and testers it is given, with fields on the prototypes", () => {
  const r = withPrototypeAdditions(extendCases(),
    ["equals", "utils", "isNot", "next", "family", "text", "inverse", "sample", "done"]);
  if (r.threw) throw r.error;
  expect(r.hits).toEqual([]);
});

test("a script's changes to the prototypes and to a matcher leave expect.extend's verdicts alone", () => {
  const even = expect.toBeEvenValue();
  const { equals } = extendContext;
  const { iterableEquality } = extendContext.utils;
  const one = new Set([1]), two = new Set([2]), oneAgain = new Set([1]), map = new Map([[1, 1]]), mapAgain = new Map([[1, 1]]);
  const testers = [iterableEquality];
  even.asymmetricMatch = () => false;
  even.toString = () => "replaced";
  const saved = [Set.prototype.has, Map.prototype.get, Array.prototype[Symbol.iterator], Set.prototype[Symbol.iterator]];
  const nothing = ({ *nothing() {} }).nothing;
  Set.prototype.has = () => false;
  Map.prototype.get = () => 0;
  Array.prototype[Symbol.iterator] = nothing;
  Set.prototype[Symbol.iterator] = nothing;
  Object.prototype.pass = false;
  try {
    expect({ n: 4 }).toEqual({ n: even });
    expect(even.toAsymmetricMatcher()).toBe("toBeEvenValue<>");
    expect(equals(one, two, testers)).toBe(false);
    expect(equals(one, oneAgain, testers)).toBe(true);
    expect(equals(map, mapAgain, testers)).toBe(true);
    expect(equals([1, 2], [1, 2], testers)).toBe(true);
  } finally {
    Set.prototype.has = saved[0];
    Map.prototype.get = saved[1];
    Array.prototype[Symbol.iterator] = saved[2];
    Set.prototype[Symbol.iterator] = saved[3];
    delete Object.prototype.pass;
  }
});

// failure messages that print asymmetric matchers inside their values: the values first, then every case in one
// function, so that running them looks up nothing but what the messages print (the messages are joined with a
// template, which looks up nothing either)
const nestedMatcherCases = () => {
  const sample = {};
  const selfHolding = expect.toBeEvenValue(sample);
  sample.m = selfHolding;
  const v = {
    obj: { n: expect.any(NumberCtor) }, objActual: { n: "a" },
    list: [expect.stringContaining("x"), expect.closeTo(1)], listActual: ["a", 5],
    set: new Set([expect.toBeEvenValue(2)]), setActual: new Set([3]),
    map: new Map([[expect.anything(), expect.not.toBeEvenValue()]]), mapActual: new Map([[null, 4]]),
    err: Object.assign(new ErrorCtor("e"), { v: expect.objectContaining({ k: 1 }) }),
    errActual: Object.assign(new ErrorCtor("e"), { v: 1 }),
    self: { m: selfHolding }, selfActual: { m: 1 },
  };
  return () => {
    let obj = "", list = "", set = "", map = "", err = "", self = "";
    try { expect(v.objActual).toEqual(v.obj); } catch (e) { obj = e.message; }
    try { expect(v.listActual).toEqual(v.list); } catch (e) { list = e.message; }
    try { expect(v.setActual).toStrictEqual(v.set); } catch (e) { set = e.message; }
    try { expect(v.mapActual).toEqual(v.map); } catch (e) { map = e.message; }
    try { expect(v.errActual).toEqual(v.err); } catch (e) { err = e.message; }
    try { expect(v.selfActual).toMatchObject(v.self); } catch (e) { self = e.message; }
    return `${obj}\n${list}\n${set}\n${map}\n${err}\n${self}`;
  };
};
const NESTED_MATCHER_MESSAGES = [
  "Expected { n: 'a' } to equal { n: Any<Number> }",
  "Expected [ 'a', 5 ] to equal [ StringContaining \"x\", NumberCloseTo 1 (2 digits) ]",
  "Expected Set(1) { 3 } to strictly equal Set(1) { toBeEvenValue<2> }",
  "Expected Map(1) { null => 4 } to equal Map(1) { Anything => not.toBeEvenValue<> }",
  'Expected Error: e { v: 1 } to equal Error: e { v: ObjectContaining {"k": 1} }',
  'Expected { m: 1 } to match object { m: toBeEvenValue<Object {\n  "m": [Circular],\n}> }',
].join("\n");

test("a failure message prints a matcher inside a value looking up nothing a script can replace", () => {
  const r = wire.watch(nestedMatcherCases());
  if (r.threw) throw r.error;
  // (each failure throws an AssertionError, whose constructor defines its name: assigning it would be a lookup)
  expect(r.hits.filter((h) => !VALUE_READS.test(h))).toEqual([]);
  expect(r.value).toBe(NESTED_MATCHER_MESSAGES);
});

test("a failure message prints a matcher inside a value alike with fields on the prototypes", () => {
  const r = withPrototypeAdditions(nestedMatcherCases(),
    ["display", "text", "name", "sample", "inverse", "hasSample", "kind", "match", "precision", "printing", "spec",
      "describe", "asymmetric"]);
  if (r.threw) throw r.error;
  expect(r.hits).toEqual([]);
  expect(r.value).toBe(NESTED_MATCHER_MESSAGES);
});

// a matcher's class is its constructor, and an expectation's class its constructor, so a script reaches both
test("a matcher's class has no static member the library calls", () => {
  const MatcherClass = expect.any(NumberCtor).constructor;
  expect(Object.getOwnPropertyNames(MatcherClass).sort()).toEqual(["length", "name", "prototype"]);
  expect(Reflect.ownKeys(expect.any(NumberCtor))).toEqual([]);
});

test("statics a script puts on a matcher's class change no verdict and no message", () => {
  const MatcherClass = expect.any(NumberCtor).constructor;
  const forged = () => ({ kind: "x", equivalent: () => true, display: () => "FORGED", ownEquality: false });
  let message = "";
  withProperties(MatcherClass, { is: () => false, spec: forged }, () => {
    try {
      expect(expect.any(NumberCtor)).toEqual(expect.any(String));
    } catch (e) {
      message = e.message;
    }
  });
  expect(message).toBe("Expected Any<Number> to equal Any<String>");
});

test("a script cannot make a matcher from a spec of its own", () => {
  const MatcherClass = expect.any(NumberCtor).constructor;
  const spec = { kind: "x", display: () => "FORGED", text: () => "T", match: () => true, asymmetric: () => "A" };
  class Subclass extends MatcherClass {
    constructor() {
      super(spec);
    }
  }
  expect(() => new MatcherClass(spec)).toThrow(TypeErrorCtor);
  expect(() => new MatcherClass({}, spec)).toThrow(TypeErrorCtor);
  expect(() => new Subclass()).toThrow(TypeErrorCtor);
});

test("statics a script puts on an expectation's classes change no verdict", async () => {
  const ExpectationClass = expect(1).constructor;
  const PromiseExpectationClass = expect(PromiseCtor.resolve(1)).resolves.constructor;
  expect(Object.getOwnPropertyNames(ExpectationClass).sort()).toEqual(["length", "name", "prototype"]);
  expect(Object.getOwnPropertyNames(PromiseExpectationClass).sort()).toEqual(["length", "name", "prototype"]);
  const resolved = withProperties(ExpectationClass, { custom: () => {} }, () =>
    withProperties(PromiseExpectationClass, { run: () => PromiseCtor.resolve(), forward: () => {} }, () => {
      expect.extend({ toBeSeven: (v) => ({ pass: v === 7, message: () => "not seven" }) });
      return outcome(expect(PromiseCtor.resolve(2)).resolves.toBe(1));
    }));
  expect(() => expect(1).toBeSeven()).toThrow("not seven");
  expect(await outcome(expect(PromiseCtor.resolve(1)).resolves.toBeSeven())).toBe("not seven");
  expect(await resolved).toBe("Expected 2 to be 1");
});

test("a setter on Error.prototype.name sees no failing assertion's name", () => {
  const saved = Object.getOwnPropertyDescriptor(ErrorCtor.prototype, "name");
  const seen = [];
  let error;
  Object.defineProperty(ErrorCtor.prototype, "name", {
    configurable: true,
    get() {
      return "Error";
    },
    set(v) {
      seen.push(v);
    },
  });
  try {
    try {
      expect(1).toBe(2);
    } catch (e) {
      error = e;
    }
  } finally {
    Object.defineProperty(ErrorCtor.prototype, "name", saved);
  }
  expect(seen).toEqual([]);
  expect(Object.getOwnPropertyDescriptor(error, "name")).toEqual({
    value: "AssertionError", writable: true, enumerable: true, configurable: true,
  });
});

test("toThrow with a matcher prints it, whatever its class's prototype names", () => {
  const prototype = expect.any(NumberCtor).constructor.prototype;
  let message = "";
  withProperties(prototype, { name: "Forged", message: "forged" }, () => {
    try {
      expect(() => {
        throw new ErrorCtor("a");
      }).toThrow(expect.stringContaining("x"));
    } catch (e) {
      message = e.message;
    }
  });
  expect(message).toBe('Expected the function to throw StringContaining "x" but it threw: Error: a');
});

test("a constructor a script puts on the matchers' prototype changes no toBeInstanceOf message", () => {
  const m = expect.arrayContaining([1]);
  // a class of the test's own: the tripwire turns an intrinsic's name into a getter, which a message does not call
  class Other {}
  let message = "";
  withProperties(Object.getPrototypeOf(m), { constructor: { name: "Forged" } }, () => {
    try {
      expect(m).toBeInstanceOf(Other);
    } catch (e) {
      message = e.message;
    }
  });
  expect(message).toBe("Expected ArrayContaining [1] to be an instance of Other");
});

test("a message a script puts on the matchers' prototype matches no toThrow text", async () => {
  const m = expect.any(Number);
  const thrower = () => {
    throw m;
  };
  const outcomes = [];
  await withProperties(Object.getPrototypeOf(m), { message: "forged" }, async () => {
    for (const run of [
      () => expect(thrower).toThrow("forged"),
      () => expect(thrower).toThrow(/forged/),
      () => expect(Promise.reject(m)).rejects.toThrow("forged"),
    ]) {
      try {
        await run();
        outcomes.push("passed");
      } catch (e) {
        outcomes.push(e.name);
      }
    }
  });
  expect(outcomes).toEqual(["AssertionError", "AssertionError", "AssertionError"]);
});

test("a messages field a script puts on Object.prototype changes no snapshot and no toAsymmetricMatcher text", () => {
  // the settings a snapshot and toAsymmetricMatcher print with carry messages: false of their own, so the field a
  // failure message's settings set is not looked up on Object.prototype
  const nested = expect.toBeOneOf([expect.toBeOneOf([1])]);
  withProperties(Object.prototype, { messages: true }, () => {
    expect(nested.toAsymmetricMatcher()).toBe("toBeOneOf<Array [\n  ToBeOneOf,\n]>");
    expect({ a: nested }).toMatchInlineSnapshot(`
{
  "a": ToBeOneOf,
}
`);
  });
});

test("a failure message prints a matcher's sample looking up nothing a script can replace", () => {
  const v = {
    pattern: expect.stringMatching(/x/i), contained: expect.arrayContaining([new Map([[1, new Set([2])]])]),
    shape: expect.objectContaining({ k: [1] }), oneOf: new Set([expect.not.toBeOneOf([3])]), three: new Set([3]),
  };
  const r = wire.watch(() => {
    let a = "", b = "", c = "", d = "";
    try { expect({ s: "a" }).toEqual({ s: v.pattern }); } catch (e) { a = e.message; }
    try { expect([0]).toEqual(v.contained); } catch (e) { b = e.message; }
    try { expect([{}]).toEqual([v.shape]); } catch (e) { c = e.message; }
    try { expect(v.three).toEqual(v.oneOf); } catch (e) { d = e.message; }
    return `${a}\n${b}\n${c}\n${d}`;
  });
  if (r.threw) throw r.error;
  expect(r.hits.filter((h) => !VALUE_READS.test(h))).toEqual([]);
  expect(r.value).toBe([
    "Expected { s: 'a' } to equal { s: StringMatching /x/i }",
    "Expected [ 0 ] to equal ArrayContaining [Map {1 => Set {2}}]",
    'Expected [ {} ] to equal [ ObjectContaining {"k": [1]} ]',
    "Expected Set(1) { 3 } to equal Set(1) { not.toBeOneOf<[3]> }",
  ].join("\n"));
});

// an async matcher and a sync one whose result is an object: the prelude settles the first inside a Promise of its own
// and looks for a then on the second only where the result or a prototype below Object.prototype has one. The tripwire
// leaves every Promise built-in an accessor, as a script could, so here the first is settled through the then the
// realm started with; the cases that replace a Promise built-in a script can reach are in
// tests/built-ins/Goccia/expect/extend.js, where they meet the built-ins as the realm made them
expect.extend({
  toBeEvenLater: async (actual) => ({ pass: actual % 2 === 0, message: () => "odd later" }),
});

// what a pending assertion settled with: its message when it rejected, "passed" otherwise (a copy of
// tests/built-ins/Goccia/expect/helpers/promise-species.js's: a test run with -P reads only its own directory)
const outcome = async (assertion) => {
  try {
    await assertion;
    return "passed";
  } catch (e) {
    return e.message;
  }
};

test("an async expect.extend matcher, awaited, looks up nothing a script can replace but the species then asks for", async () => {
  const r = await wire.watchAsync(async () => {
    await expect(4).toBeEvenLater();
    await expect(3).not.toBeEvenLater();
    const message = await outcome(expect(3).toBeEvenLater());
    return message;
  });
  if (r.threw) throw r.error;
  expect(r.value).toBe("odd later");
  // the tripwire makes Promise.prototype.constructor a getter, which a script could have done too, so the library
  // does not await the result but settles it through the realm's then, which asks the constructor for the species of
  // the Promise it makes (ECMA-262 27.2.5.4 step 3, 7.3.22 SpeciesConstructor); that Promise is not the one the
  // assertion returns, so what it answers changes nothing. The failure's error defines its name, as every failing
  // assertion's does, so it sets nothing on Error.prototype
  expect(r.hits.filter((h) => !VALUE_READS.test(h))).toEqual([
    "Promise[Symbol.species] getter", "Promise[Symbol.species] getter", "Promise[Symbol.species] getter",
  ]);
});

test("a then on Object.prototype makes no sync expect.extend result a thenable", () => {
  Object.prototype.then = () => "replaced";
  let returned, thrown;
  try {
    returned = expect(4).toBeEvenValue();
    try {
      expect(3).toBeEvenValue();
    } catch (e) {
      thrown = e.message;
    }
  } finally {
    delete Object.prototype.then;
  }
  expect(returned).toBe(undefined);
  expect(thrown).toBe("odd");
});

test("a sync expect.extend matcher reads no then from Object.prototype", () => {
  const r = withPrototypeAdditions(() => {
    expect(4).toBeEvenValue();
    expect(3).not.toBeEvenValue();
  }, ["then", "pass", "message"]);
  if (r.threw) throw r.error;
  expect(r.hits).toEqual([]);
});

test("expect.stringMatching with a string runs its own pattern", () => {
  // the matcher's pattern is its own RegExp: matching and comparing it look up nothing on RegExp.prototype
  watched(() => expect("abc").toEqual(expect.stringMatching("b")));
  watched(() => expect(expect.stringMatching("b")).toEqual(expect.stringMatching("b")));
});

test("expect.stringMatching reads a pattern's source before its flags and compares canonical flags", () => {
  const reads = [];
  const sample = /x/g;
  Object.defineProperty(sample, "source", { get() { reads[reads.length] = "source"; return "x"; } });
  Object.defineProperty(sample, "flags", { get() { reads[reads.length] = "flags"; return "ig"; } });
  const m = expect.stringMatching(sample);
  expect(reads).toEqual(["source", "flags"]);
  expect("X").toEqual(m);
  expect(m).toEqual(expect.stringMatching(/x/gi));
});

test.each([[1, 2, 3], [2, 3, 5]])("test.each %i + %i is %i", (a, b, sum) => {
  expect(watched(() => a + b)).toBe(sum);
});
