/*---
description: Prelude built-ins build their descriptors, records and lists so that a field or index a script adds to Object.prototype or Array.prototype is never read or written
features: [Intl, Temporal, Response, Uint8Array, structuredClone, iterator-helpers, explicit-resource-management, decorators, experimental-ast, vitest]
---*/

import * as JSON5 from "goccia:json5";
import * as CSV from "goccia:csv";
import * as TSV from "goccia:tsv";
import * as semver from "goccia:semver";
import * as YAML from "goccia:yaml";
import { parse } from "goccia:ast";
import * as JSONL from "goccia:jsonl";
import { AsyncLocalStorage } from "node:async_hooks";
import { vi } from "vitest";
import { withPrototypeAdditions } from "./helpers/tripwire.js";

const clean = (fn, names) => {
  const r = withPrototypeAdditions(fn, names);
  if (r.threw) throw r.error;
  expect(r.hits).toEqual([]);
  return r.value;
};

test("descriptor fields on Object.prototype", () => {
  expect(clean(() => new Intl.Locale("en-US").baseName)).toBe("en-US");
  expect(clean(() => new Response("hi").status)).toBe(200);
  expect(clean(() => new Headers({ a: "1" }).get("a"))).toBe("1");
  expect(clean(() => structuredClone({ a: [1] }))).toEqual({ a: [1] });
  // an error's message is copied only from a data property: its descriptor is not asked for a value it does not hold
  const lazy = Object.defineProperty(new Error("m"), "message", { get: () => "from the getter" });
  expect(clean(() => Object.hasOwn(structuredClone(lazy), "message"))).toBe(false);
});

test("record fields on Object.prototype", () => {
  // the property bags have no prototype: the specification reads their fields with Get, which would reach
  // Object.prototype for a field the bag lacks; only the built-ins' own records are under test
  expect(clean(() => new Temporal.Duration(0, 0, 0, 0, 1).toString())).toBe("PT1H");
  expect(clean(() => Temporal.PlainDate.from("2020-01-15").with({ __proto__: null, day: 1 }).toString())).toBe("2020-01-01");
  expect(clean(() => Temporal.Duration.from("PT1.5S").with({ __proto__: null, minutes: 2 }).toString())).toBe("PT2M1.5S");
  const time = new Temporal.PlainTime(1, 2);
  expect(clean(() => time.with({ __proto__: null, hour: 3 }).toString())).toBe("03:02:00");
});

test("options, results and lookup tables", () => {
  expect(clean(() => atob("YQ=="))).toBe("a");
  expect(clean(() => new Uint8Array(1).setFromHex("ff"))).toEqual({ read: 2, written: 1 });
  expect(clean(() => JSON5.stringify("ab"))).toBe("'ab'");
});

test("the helpers' own lists", () => {
  expect(clean(() => [1, 2][Symbol.iterator]().toArray())).toEqual([1, 2]);
  expect(clean(() => [1, 2, 3].values().chunks(2).toArray())).toEqual([[1, 2], [3]]);
  const stack = new DisposableStack();
  expect(clean(() => { stack.defer(() => {}); stack.dispose(); return stack.disposed; })).toBe(true);
});

test("array indices on Array.prototype and Object.prototype", () => {
  // the decoding table has no prototype: a code unit outside the alphabet is refused, not decoded by an inherited
  // entry
  const r = withPrototypeAdditions(() => Uint8Array.fromBase64("!!!!"));
  expect(r.threw).toBe(true);
  expect(r.error instanceof SyntaxError).toBe(true);
  expect(r.hits).toEqual([]);
  expect(Array.from(clean(() => Uint8Array.fromBase64("AQID")))).toEqual([1, 2, 3]);
});

// Each case below traps the field, option and table names of the prelude it covers (with the descriptor fields,
// Temporal's record fields and the first 64 indices): a built-in reads and writes only its own records, lists and
// tables, so none of the traps records anything. A property bag a test passes in has no prototype, as a script's
// bag is read with Get by the specifications.
describe("builtins5", () => {
  const NAMES = ["keys", "groups", "has", "init", "access", "metadata", "addInitializer", "fieldInits", "fieldExtra"];
  test("Object.groupBy and Map.groupBy", () => {
    const o = clean(() => Object.groupBy([1, 2, 3], (x) => (x % 2 ? "odd" : "even")), NAMES);
    expect([o.odd, o.even, Object.getPrototypeOf(o.odd) === Array.prototype]).toEqual([[1, 3], [2], true]);
    expect(clean(() => Map.groupBy([1, 2, 3], (x) => x % 2).get(1), NAMES)).toEqual([1, 3]);
  });
  test("Promise.allKeyed and Promise.allSettledKeyed", async () => {
    const all = clean(() => Promise.allKeyed({ __proto__: null, a: 1, b: Promise.resolve(2) }), NAMES);
    const settled = clean(() => Promise.allSettledKeyed({ __proto__: null, a: 1 }), NAMES);
    expect({ ...(await all) }).toEqual({ a: 1, b: 2 });
    expect((await settled).a.value).toBe(1);
  });
  test("decorators", () => {
    // (the test's own notes as text: its own list stores would reach the index traps)
    let seen = "";
    const C = clean(() => {
      const note = (value, context) => { seen += Object.keys(context.access).join() + ";"; };
      class C { @note accessor x = 1; @note field = 2; @note method() {} @note set s(v) {} }
      return C;
    }, NAMES);
    expect(seen).toBe("get,set,has;get,set,has;get,has;set,has;");
    expect(new C().x).toBe(1);
  });
  test("decorators of an element a later one of the same name replaced", () => {
    // the getter's decorator sees the method that replaced it, and the method's sees an accessor
    const C = clean(() => {
      const replace = () => () => 3;
      class C { @replace get x() { return 1; } x() { return 2; } @replace y() { return 1; } get y() { return 2; } }
      return C;
    }, NAMES);
    expect(typeof C).toBe("function");
  });
  test("__lookupGetter__ and __lookupSetter__ of a data property", () => {
    expect(clean(() => ({ a: 1 }).__lookupGetter__("a"), NAMES)).toBe(undefined);
    expect(clean(() => ({ a: 1 }).__lookupSetter__("a"), NAMES)).toBe(undefined);
  });
});

describe("disposal", () => {
  test("a using block's capability list", () => {
    let log = "";
    clean(() => {
      using a = { [Symbol.dispose]() { log += "a"; } };
      using b = null;
      using c = { [Symbol.dispose]() { log += "c"; } };
    });
    expect(log).toBe("ca");
  });
});

describe("csv and tsv", () => {
  // the parsers' own records and lists (fields, rows, options, chunk results) and the rows a script receives, whose
  // fields and elements are defined (CreateDataPropertyOrThrow), not assigned; "0" to "63" are trapped as indices
  const NAMES = ["fields", "pos", "consumed", "value", "quoted", "delimiter", "headers", "skipEmptyLines", "values",
    "read", "done", "error", "row", "column", "name", "age"];
  const isPlain = (rows) => rows.every((r) => Object.getPrototypeOf(r) === Object.prototype);
  test("an empty chunk's byte-order mark", () => {
    expect(clean(() => CSV.parseChunk("", { __proto__: null })).done).toBe(true);
    expect(clean(() => TSV.parseChunk("", { __proto__: null })).done).toBe(true);
  });
  test("CSV.parse and TSV.parse records", () => {
    const csv = clean(() => CSV.parse("name,age,0\nAl,3,x\n\"B, o\",4,y\nCy"), NAMES);
    expect(csv).toEqual([{ name: "Al", age: "3", 0: "x" }, { name: "B, o", age: "4", 0: "y" }, { name: "Cy", age: "", 0: "" }]);
    expect(isPlain(csv)).toBe(true);
    const tsv = clean(() => TSV.parse("name\tage\nAl\t3\nBo\t4"), NAMES);
    expect(tsv).toEqual([{ name: "Al", age: "3" }, { name: "Bo", age: "4" }]);
    expect(isPlain(tsv)).toBe(true);
  });
  test("CSV.parse and TSV.parse rows without headers", () => {
    const options = { __proto__: null, headers: false };
    const csv = clean(() => CSV.parse("a,b,c\nd,e,f", options), NAMES);
    expect(csv).toEqual([["a", "b", "c"], ["d", "e", "f"]]);
    expect(Array.isArray(csv) && csv.every((r) => Array.isArray(r))).toBe(true);
    expect(clean(() => TSV.parse("a\tb\nc\td", options), NAMES)).toEqual([["a", "b"], ["c", "d"]]);
  });
  test("a reviver's records and rows", () => {
    const up = (k, v) => v + "!";
    expect(clean(() => CSV.parse("name,age\nAl,3", undefined, up), NAMES)).toEqual([{ name: "Al!", age: "3!" }]);
    expect(clean(() => CSV.parse("a,b", { __proto__: null, headers: false }, up), NAMES)).toEqual([["a!", "b!"]]);
    expect(clean(() => TSV.parse("name\nAl", undefined, up), NAMES)).toEqual([{ name: "Al!" }]);
  });
  test("parseChunk's values", () => {
    const r = clean(() => CSV.parseChunk("name,age\nAl,3\nBo,4\n"), NAMES);
    expect([r.values, r.done, r.error]).toEqual([[{ name: "Al", age: "3" }, { name: "Bo", age: "4" }], true, null]);
    const t = clean(() => TSV.parseChunk("a\tb\nc\td\n", { __proto__: null, headers: false }), NAMES);
    expect(t.values).toEqual([["a", "b"], ["c", "d"]]);
  });
  test("stringify and its replacer", () => {
    const records = [{ name: "a", age: 1 }, { name: "b", age: 2 }];
    expect(clean(() => CSV.stringify(records), NAMES)).toBe("name,age\na,1\nb,2");
    expect(clean(() => CSV.stringify(records, undefined, (k, v) => v), NAMES)).toBe("name,age\na,1\nb,2");
    expect(clean(() => TSV.stringify([["a", "b"]], undefined, (k, v) => v), NAMES)).toBe("a\tb");
  });
});

describe("json5", () => {
  const NAMES = ["lineNumber", "columnNumber", "source"];
  test("a parse error's position", () => {
    const r = withPrototypeAdditions(() => JSON5.parse("{a:"), NAMES);
    expect(r.threw).toBe(true);
    expect([r.error.lineNumber, r.error.columnNumber]).toEqual([1, 4]);
    expect(r.hits).toEqual([]);
  });
  test("a trailing-CR parse error reads no prototype index past end of text", () => {
    const r = withPrototypeAdditions(() => JSON5.parse("/*\r"), NAMES);
    expect(r.threw).toBe(true);
    expect([r.error.lineNumber, r.error.columnNumber]).toEqual([2, 1]);
    expect(r.hits).toEqual([]);
  });
  test("a reviver's replacement of an element it deleted", () => {
    // (a method: the reviver's this is the holder)
    const { reviver } = { reviver(k, v) { if (k === "0") { delete this[0]; return 5; } return v; } };
    const r = clean(() => JSON5.parse("[1, 2]", reviver));
    expect(r).toEqual([5, 2]);
  });
  test("a replacement the holder refuses, as JSON.parse ignores it", () => {
    // the element after the one being revived made non-configurable: CreateDataProperty refuses the replacement
    const { reviver } = { reviver(k, v) {
      if (k === "0") Object.defineProperty(this, "1", { value: 2, writable: true, configurable: false });
      return v;
    } };
    expect(JSON5.parse("[1, 2]", reviver)).toEqual(JSON.parse("[1, 2]", reviver));
  });
  test("a reviver's context", () => {
    let sources = "";
    clean(() => JSON5.parse("[1, 'x']", (k, v, context) => { sources += (Object.hasOwn(context, "source") ? context.source : "-") + ";"; return v; }), NAMES);
    expect(sources).toBe("1;'x';-;");
  });
});

describe("semver", () => {
  const NAMES = ["options", "loose", "includePrerelease", "rtl", "raw", "version", "major", "minor", "patch",
    "prerelease", "build", "operator", "semver", "value", "range", "set"];
  test("SemVer, Comparator and Range objects", () => {
    expect(clean(() => semver.parse("1.2.3-beta.1").prerelease, NAMES)).toEqual(["beta", 1]);
    expect(clean(() => new semver.SemVer("1.2.3").inc("minor").version, NAMES)).toBe("1.3.0");
    expect(clean(() => new semver.Comparator(">=1.0.0").operator, NAMES)).toBe(">=");
    expect(clean(() => new semver.Range(">=1.0.0 <2.0.0").set.length, NAMES)).toBe(1);
    // the version list the dispatcher is given as JSON (JSON.stringify reads a list's toJSON)
    expect(clean(() => semver.sort(["1.10.0", "1.2.0"]), [...NAMES, "toJSON"])).toEqual(["1.2.0", "1.10.0"]);
  });
  test("inc() updates a version's own fields in place", () => {
    const v = Object.seal(new semver.SemVer("1.2.3"));
    expect(clean(() => v.inc("patch").version, NAMES)).toBe("1.2.4");
  });
});

describe("intl", () => {
  test("a locale's repeated keyword", () => {
    expect(clean(() => new Intl.Locale("en-u-ca-buddhist-ca-gregory").calendar, ["dup"])).toBe("buddhist");
  });
  test("a lunisolar month's parts", () => {
    const f = new Intl.DateTimeFormat("zh-u-ca-chinese", { __proto__: null, month: "numeric", timeZone: "UTC" });
    expect(typeof clean(() => f.format(0))).toBe("string");
  });
});

describe("fetch", () => {
  test("the init dictionaries of Response.error and Response.redirect", () => {
    const NAMES = ["status", "statusText", "headers"];
    expect(clean(() => Response.error().type, NAMES)).toBe("error");
    expect(clean(() => Response.redirect("https://example.com/", 301).status, NAMES)).toBe(301);
    expect(clean(() => new Response("x").clone().status, NAMES)).toBe(200);
  });
});

describe("proxy handlers", () => {
  // the traps a handler leaves out are looked up on it
  const TRAPS = ["apply", "construct", "has", "ownKeys", "getOwnPropertyDescriptor", "defineProperty", "deleteProperty",
    "getPrototypeOf", "setPrototypeOf", "isExtensible", "preventExtensions"];
  test("Blob's constructor and a tagged YAML container", () => {
    expect(clean(() => new Blob(["ab"]).size, TRAPS)).toBe(2);
    expect(clean(() => typeof Blob.prototype.slice, TRAPS)).toBe("function");
    const tagged = YAML.parse("a: !custom [1, 2]\n").a;
    expect(clean(() => [Object.keys(tagged).length, "0" in tagged, Object.getPrototypeOf(tagged) === Array.prototype], TRAPS))
      .toEqual([2, true, true]);
  });
});

describe("temporal", () => {
  test("a unit option's table and a date's time fields", () => {
    const r = withPrototypeAdditions(() => Temporal.Duration.from("PT1H").round({ __proto__: null, smallestUnit: "fortnight" }),
      ["fortnight"]);
    expect([r.threw, r.error instanceof RangeError, r.hits]).toEqual([true, true, []]);
    expect(clean(() => Temporal.PlainDate.from({ __proto__: null, year: 2020, month: 1, day: 2 }).toString())).toBe("2020-01-02");
  });
});

describe("web and modules", () => {
  test("atob of an empty string", () => {
    expect(clean(() => atob(""), ["-1", "-2"])).toBe("");
    expect(clean(() => atob(" "), ["-1", "-2"])).toBe("");
  });
  test("import.meta.resolve without a specifier", () => {
    const r = withPrototypeAdditions(() => import.meta.resolve());
    expect(r.hits).toEqual([]);
  });
});

describe("events, console, timers, async hooks and jsonl", () => {
  const NAMES = ["type", "callback", "capture", "once", "passive", "signal", "removed", "dispatching", "target",
    "currentTarget", "phase", "canceled", "stop", "stopNow", "inPassive", "timeStamp", "bubbles", "cancelable",
    "composed", "id", "callAt", "createdAt", "fn", "args", "interval", "store", "values", "read", "done", "error",
    "label", "count", "indent", "default"];
  test("EventTarget, Event, AbortController and AbortSignal", () => {
    let seen = "";
    const t = new EventTarget();
    clean(() => {
      t.addEventListener("a", () => { seen += "a"; }, { __proto__: null, once: true });
      t.dispatchEvent(new Event("a", { __proto__: null, cancelable: true }));
      t.dispatchEvent(new Event("a"));
      const c = new AbortController();
      AbortSignal.any([c.signal]);
      c.abort();
    }, NAMES);
    expect(seen).toBe("a");
  });
  test("console", () => {
    clean(() => { console.count("prototype-additions"); console.countReset("prototype-additions"); console.group(); console.groupEnd(); }, NAMES);
  });
  test("timers", () => {
    const id = clean(() => setTimeout(() => {}, 1000), NAMES);
    clean(() => clearTimeout(id), NAMES);
  });
  test("AsyncLocalStorage", () => {
    const als = new AsyncLocalStorage();
    expect(clean(() => als.run(1, () => als.getStore()), NAMES)).toBe(1);
  });
  test("jsonl", () => {
    expect(clean(() => JSONL.parse("1\n{\"a\":2}\n"), NAMES)).toEqual([1, { a: 2 }]);
    expect(clean(() => JSONL.parseChunk("1\n{\"a\":", 0, 9), NAMES).values).toEqual([1]);
  });
});

describe("goccia:ast", () => {
  test("a parse without tokens", () => {
    expect(clean(() => "tokens" in parse("1", { __proto__: null }), ["tokens"])).toBe(false);
  });
  test("a parse with tokens", () => {
    const names = ["tokens", "type", "start", "end", "loc", "line", "column", "children", "kind", "comments", "root", "source"];
    expect(clean(() => parse("a;\n", { __proto__: null, tokens: true }).tokens.length, names)).toBe(2);
  });
  test("a parse with compat modes", () => {
    const names = ["compat", "function", "var", "children", "kind", "comments", "root", "source"];
    expect(clean(() => parse("function f() { var x = 1; }\n", { __proto__: null, compat: ["function", "var"] }).root.children[0].kind, names))
      .toBe("FunctionDeclaration");
  });
});

describe("the preludes' own lists", () => {
  test("regexp, url and iterator results", () => {
    expect(clean(() => "a,b,c".split(/,/))).toEqual(["a", "b", "c"]);
    expect(clean(() => "abab".match(/b/g))).toEqual(["b", "b"]);
    expect(clean(() => "aXbX".replace(/X/g, (m, i) => i))).toBe("a1b3");
    expect(clean(() => [..."ab".matchAll(/./g)].length)).toBe(2);
    expect(clean(() => new URLSearchParams("b=2&a=1").toString())).toBe("b=2&a=1");
    expect(clean(() => { const p = new URLSearchParams("b=2&a=1"); p.sort(); return p.toString(); })).toBe("a=1&b=2");
    expect(clean(() => Iterator.zip([[1, 2], [3, 4]]).toArray())).toEqual([[1, 3], [2, 4]]);
    expect(clean(() => Math.sumPrecise([1, 2, 3]))).toBe(6);
  });
});

describe("testing", () => {
  const NAMES = ["observe", "index", "__restore", "mockImplementation", "mockImplementationOnce", "mockReturnValue",
    "mockReturnValueOnce", "mockResolvedValue", "mockResolvedValueOnce", "mockRejectedValue", "mockRejectedValueOnce",
    "mockReturnThis", "mockClear", "mockReset", "mockRestore", "getMockImplementation", "mockName", "getMockName"];
  // registered while the suite is collected: a test.each title's row index (%#)
  const eachHits = withPrototypeAdditions(() => test.each([[1]])("row %#", (x) => { expect(x).toBe(1); }), NAMES).hits;
  test("test.each titles", () => { expect(eachHits).toEqual([]); });
  // a tagged table whose last row is short reads no value past the ones given (its strings made first: the
  // engine's template-object cache is not under test here)
  const tableStrings = ["a | b\n", " | ", "\n", ""];
  tableStrings.raw = ["a | b\n", " | ", "\n", ""];
  const tableHits = withPrototypeAdditions(() => test.each(tableStrings, 1, 2, 3)("table $a", () => {}), ["a", "b"]).hits;
  test("test.each tables", () => { expect(tableHits).toEqual([]); });
  test("arguments a matcher or helper is not given", () => {
    const r = withPrototypeAdditions(() => expect.any(), NAMES);
    expect([r.threw, r.error instanceof TypeError, r.hits]).toEqual([true, true, []]);
    expect(clean(() => mock()(), NAMES)).toBe(undefined);
    expect(clean(() => { expect(() => { throw new Error("x"); }).toThrow(); return 1; }, NAMES)).toBe(1);
  });
  test("asymmetric matchers' fields and a property path's record", () => {
    expect(clean(() => { expect(1.001).toEqual(expect.closeTo(1, 2)); return 1; }, ["precision"])).toBe(1);
    expect(clean(() => { expect({ a: {} }).not.toHaveProperty("a.zz"); return 1; }, NAMES)).toBe(1);
    const failing = withPrototypeAdditions(() => expect({}).toHaveProperty([], 1), NAMES);
    expect([failing.threw, failing.hits]).toEqual([true, []]);
  });
  test("expect, mocks and spies", () => {
    clean(() => expect(1).toBe(1), NAMES);
    const f = clean(() => mock(() => 1).mockName("m"), NAMES);
    expect([f(), f.getMockName()]).toEqual([1, "m"]);
    const target = { method() { return 1; }, value: 2 };
    const spy = clean(() => spyOn(target, "method").mockReturnValue(3), NAMES);
    expect(target.method()).toBe(3);
    clean(() => spy.mockRestore(), NAMES);
    expect(target.method()).toBe(1);
    clean(() => f.mockRestore(), NAMES);
  });
});

test("vi.spyOn, and the members that drain spies", () => {
  const target = { read: () => "real" };
  const NAMES = ["target", "key", "previous"];
  const spy = clean(() => vi.spyOn(target, "read"), NAMES);
  expect(clean(() => vi.spyOn(target, "read"), NAMES)).toBe(spy);
  clean(() => vi.clearAllMocks(), NAMES);
  clean(() => vi.resetAllMocks(), NAMES);
  clean(() => vi.restoreAllMocks(), NAMES);
  expect(target.read).not.toBe(spy);
});
