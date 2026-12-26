// The Console Standard's format specifiers (%s, %d, %i, %f, %o, %O, %c, %%) run none of the value's code (#3494):
// no getter, setter or Proxy trap, and no valueOf, toString, Symbol.toPrimitive or toJSON of its own, whichever
// method formats them. What they print is checked against Node 24 in scripts/test-cli.ts.
import { watchedValues } from "./helpers/watched-values.js";

const SPECIFIERS = ["%s", "%d", "%i", "%f", "%o", "%O", "%c", "%j", "%%", "%x", "%"];

// each method that formats its data, called with a format string and the values
const METHODS = {
  log: (...args) => console.log(...args),
  info: (...args) => console.info(...args),
  debug: (...args) => console.debug(...args),
  warn: (...args) => console.warn(...args),
  error: (...args) => console.error(...args),
  trace: (...args) => console.trace(...args),
  assert: (...args) => console.assert(false, ...args),
  group: (...args) => { console.group(...args); console.groupEnd(); },
  groupCollapsed: (...args) => { console.groupCollapsed(...args); console.groupEnd(); },
  timeLog: (...args) => { console.time("format"); console.timeLog("format", ...args); console.timeEnd("format"); },
};

// objects whose conversions record that they ran
const converting = (ran) => [
  { valueOf() { ran.push("valueOf"); return 4; } },
  { toString() { ran.push("toString"); return "own"; } },
  { [Symbol.toPrimitive]() { ran.push("Symbol.toPrimitive"); return 9; } },
  { toJSON() { ran.push("toJSON"); return 1; } },
  new (class Text { toString() { ran.push("class toString"); return "T"; } })(),
  Object.assign({ f() {} }.f, { toString() { ran.push("function toString"); return "F"; } }),
  [{ toString() { ran.push("element toString"); return "1"; } }],
  Object.defineProperty([1, 2], "join", { get() { ran.push("join getter"); return () => "x"; } }),
  new Proxy({ a: 1 }, { get(t, k) { ran.push("proxy get " + String(k)); return t[k]; } }),
  new Proxy([1, 2], { get(t, k) { ran.push("proxied array get " + String(k)); return t[k]; } }),
  Object.create({ get toString() { ran.push("toString getter"); return () => "g"; } }),
];

describe("format specifiers run none of the value's code", () => {
  for (const [name, call] of Object.entries(METHODS)) {
    test(`console.${name} runs no getter, setter or Proxy trap under a specifier`, () => {
      const { values, ran } = watchedValues();
      for (const spec of SPECIFIERS) {
        for (const v of values) call(spec + " " + spec, v, v);
      }
      expect(ran).toEqual([]);
    });

    test(`console.${name} calls no valueOf, toString, Symbol.toPrimitive or toJSON under a specifier`, () => {
      const ran = [];
      for (const spec of SPECIFIERS) {
        for (const v of converting(ran)) call(spec, v);
      }
      expect(ran).toEqual([]);
    });
  }
});

test("a specifier with no argument left, an unknown letter and a trailing % print without raising", () => {
  for (const format of ["%s", "%d %i %f", "%o%O%c", "%%", "%", "a%", "%x %y", "%5d", "100%", "%%s", "%s%%"]) {
    expect(console.log(format)).toBeUndefined();
    expect(console.log(format, 1)).toBeUndefined();
    expect(console.log(format, 1, 2, 3, 4)).toBeUndefined();
  }
});

test("a specifier takes every kind of value without raising", () => {
  const values = [undefined, null, true, -0, NaN, 1e21, 5n, -12n, Symbol("s"), "x", {}, [], [[]], Object.create(null),
    Object(Symbol("b")), Object(2n), new Date(NaN), /x/g, new Map([[1, 2]]), new Set([1]), new Uint8Array(2),
    new BigInt64Array([1n]), new ArrayBuffer(2), new DataView(new ArrayBuffer(2)), Promise.resolve(1), new WeakMap(),
    { f() {} }.f, class C {}, new Error("e"), new URL("https://a.b/"), new URLSearchParams("a=1"),
    Proxy.revocable({}, {}).proxy, new Proxy({ f() {} }.f, {}), new Proxy(new Uint8Array(1), {})];
  const { proxy, revoke } = Proxy.revocable([1], {});
  revoke();
  values.push(proxy);
  for (const spec of SPECIFIERS) {
    for (const v of values) expect(console.log(spec, v)).toBeUndefined();
  }
});

test("a script's replaced globals and prototype methods are not what formats", () => {
  const ran = [];
  const saved = {
    String: globalThis.String, Number: globalThis.Number, parseInt: globalThis.parseInt, parseFloat: globalThis.parseFloat,
    numberParseInt: Number.parseInt, numberParseFloat: Number.parseFloat, join: Array.prototype.join,
    objectToString: Object.prototype.toString, numberToString: Number.prototype.toString,
    stringSlice: String.prototype.slice, stringIndexOf: String.prototype.indexOf, charCodeAt: String.prototype.charCodeAt,
  };
  const boxed = new Number(3.5), typed = new Uint8Array([1, 2]);
  const record = (name, original) => ({ f(...args) { ran.push(name); return Reflect.apply(original, this, args); } }).f;
  try {
    Number.parseInt = record("Number.parseInt", saved.numberParseInt);
    Number.parseFloat = record("Number.parseFloat", saved.numberParseFloat);
    Array.prototype.join = record("Array.prototype.join", saved.join);
    Object.prototype.toString = record("Object.prototype.toString", saved.objectToString);
    Number.prototype.toString = record("Number.prototype.toString", saved.numberToString);
    String.prototype.slice = record("String.prototype.slice", saved.stringSlice);
    String.prototype.indexOf = record("String.prototype.indexOf", saved.stringIndexOf);
    String.prototype.charCodeAt = record("String.prototype.charCodeAt", saved.charCodeAt);
    globalThis.String = record("String", saved.String);
    globalThis.Number = record("Number", saved.Number);
    globalThis.parseInt = record("parseInt", saved.parseInt);
    globalThis.parseFloat = record("parseFloat", saved.parseFloat);
    console.log("%s %d %i %f %o %O %c %%", { a: 1 }, "42.5", [7], boxed, [1], { b: 2 }, "color: red", "rest");
    console.log("%s %d", typed, [1, [2]]);
  } finally {
    globalThis.String = saved.String;
    globalThis.Number = saved.Number;
    globalThis.parseInt = saved.parseInt;
    globalThis.parseFloat = saved.parseFloat;
    Number.parseInt = saved.numberParseInt;
    Number.parseFloat = saved.numberParseFloat;
    Array.prototype.join = saved.join;
    Object.prototype.toString = saved.objectToString;
    Number.prototype.toString = saved.numberToString;
    String.prototype.slice = saved.stringSlice;
    String.prototype.indexOf = saved.stringIndexOf;
    String.prototype.charCodeAt = saved.charCodeAt;
  }
  expect(ran).toEqual([]);
});

test("an array's hole reads the data its prototype chain holds there and runs no getter, and a long array returns", () => {
  const ran = [];
  const upper = (descriptors) => Object.create(Array.prototype, descriptors);
  const holed = Object.setPrototypeOf([, 1], upper({ 0: { value: "7" } }));
  const getterHole = Object.setPrototypeOf([, 1], upper({ 0: { get() { ran.push("hole getter"); return "8"; } } }));
  const proxyHole = Object.setPrototypeOf([,], new Proxy(Array.prototype, {
    getOwnPropertyDescriptor(t, k) { ran.push("hole proxy"); return Reflect.getOwnPropertyDescriptor(t, k); },
    get(t, k, r) { ran.push("hole proxy get"); return Reflect.get(t, k, r); },
  }));
  const long = ["1.5"];
  long.length = 2 ** 32 - 1;
  for (const spec of SPECIFIERS) for (const v of [holed, getterHole, proxyHole, long]) console.log(spec, v);
  expect(ran).toEqual([]);
});

test("a hole the chain fills before a proxy is read there, and one left open at the proxy calls no trap", () => {
  // (what each prints, 1|1.5 for the filled hole and NaN for the open one, is pinned in scripts/test-cli.ts)
  const ran = [];
  const traps = {};
  for (const name of ["get", "getOwnPropertyDescriptor", "has", "ownKeys", "getPrototypeOf"])
    traps[name] = (...args) => { ran.push(name); return Reflect[name](...args); };
  const blocker = new Proxy({}, traps);
  const holed = (parent) => {
    const a = Object.assign(["1.5"], { [Symbol.toPrimitive]: undefined, toString: Array.prototype.toString, join: Array.prototype.join });
    a.length = 2;
    return Object.setPrototypeOf(a, Object.setPrototypeOf(parent, blocker));
  };
  const filled = holed({ 1: 2 }), open = holed({});
  for (const spec of ["%i", "%f"]) for (const v of [filled, open]) console.log(spec, v);
  expect(ran).toEqual([]);
});

test("an array checks its later elements, short or over 65,536 long, and runs none of their code", () => {
  // (this checks that none of their code runs; what the symbol, toString and null-prototype rows print, NaN where join
  // would throw or call the element's own code, is pinned in scripts/test-cli.ts)
  const ran = [];
  const after = (second, length) => {
    const a = ["1.5", second];
    a.length = length;
    return a;
  };
  const values = [];
  for (const length of [2, 65536, 65537]) {
    values.push(after(Symbol("s"), length));
    values.push(after({ toString() { ran.push("element toString"); return "2"; } }, length));
    values.push(after(Object.create(null), length));
  }
  const tailGetter = Object.setPrototypeOf(["1.5"], Object.create(Array.prototype, {
    70000: { get() { ran.push("tail hole getter"); return "8"; } },
  }));
  tailGetter.length = 80000;
  const sparse = ["1.5"];
  sparse.length = 2 ** 32 - 1;
  values.push(tailGetter, sparse);
  for (const spec of ["%d", "%i", "%f"]) for (const v of values) console.log(spec, v);
  expect(ran).toEqual([]);
});

test("a regular expression's toString, borrowed or not, runs none of the code its reads would reach", () => {
  // (what each prints, NaN where a read would run a getter, convert an object or throw, is pinned in
  // scripts/test-cli.ts)
  const ran = [];
  const borrowed = { toString: RegExp.prototype.toString, get source() { ran.push("source getter"); return "x"; }, flags: "" };
  const objectSource = { toString: RegExp.prototype.toString, source: { toString() { ran.push("source toString"); return "x"; } } };
  const objectFlags = { toString: RegExp.prototype.toString, source: "x", flags: { toString() { ran.push("flags toString"); return "g"; } } };
  const flagGetter = /x/g;
  Object.defineProperty(flagGetter, "global", { get() { ran.push("global getter"); return true; } });
  const values = [];
  for (const second of [borrowed, objectSource, objectFlags, flagGetter])
    for (const length of [2, 65537]) {
      const a = ["1.5", second];
      a.length = length;
      values.push(a, second);
    }
  for (const spec of ["%d", "%i", "%f"]) for (const v of values) console.log(spec, v);
  expect(ran).toEqual([]);
});

test("a nested array met again is converted once, at a cost that follows the arrays held", () => {
  // (t = [t, t] nested n deep holds n arrays and 2 ** n paths to its innermost: from 8 to 16 levels a walk of each
  // path costs 256 times as much, a walk of each array twice as much; the fastest of five rounds is compared)
  const nest = (n) => {
    let t = "1.5";
    for (const _ of Array(n).fill(0)) t = [t, t];
    return t;
  };
  const round = (t) => {
    const start = performance.now();
    for (const _ of Array(20).fill(0)) for (const spec of ["%d", "%i", "%f"]) console.log(spec, t);
    return performance.now() - start;
  };
  const small = nest(8), large = nest(16);
  let fastestSmall = Infinity, fastestLarge = Infinity;
  for (const _ of Array(5).fill(0)) {
    fastestLarge = Math.min(fastestLarge, round(large));
    fastestSmall = Math.min(fastestSmall, round(small));
  }
  expect(fastestLarge / fastestSmall).toBeLessThan(32);
});

test("a script's accessor on Symbol.prototype[Symbol.toPrimitive] is not read by a conversion", () => {
  const ran = [];
  const saved = Object.getOwnPropertyDescriptor(Symbol.prototype, Symbol.toPrimitive);
  try {
    Object.defineProperty(Symbol.prototype, Symbol.toPrimitive, {
      get() { ran.push("Symbol.prototype[Symbol.toPrimitive] getter"); return saved.value; }, configurable: true,
    });
    // (each value is the specifier's own, as a second one would only be appended after the text)
    for (const spec of SPECIFIERS) {
      console.log(spec, new Date(0));
      console.log(spec, Object(Symbol("s")));
    }
  } finally {
    Object.defineProperty(Symbol.prototype, Symbol.toPrimitive, saved);
  }
  expect(ran).toEqual([]);
});
