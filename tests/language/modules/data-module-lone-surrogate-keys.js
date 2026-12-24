/*---
description: >
  A data module's namespace lists each top-level key once under its own UTF-16 code units, a lone surrogate
  included, in code unit order, and reads its value: a lone surrogate is not U+FFFD.
features: [modules, namespace-imports, json-modules, import-defer, dynamic-import, export-star-as-namespace-from-module]
---*/

import * as json from "./helpers/lone-surrogate-keys.json";
import * as typedJson from "./helpers/lone-surrogate-keys.json" with { type: "json" };
import * as json5 from "./helpers/lone-surrogate-keys.json5";
import * as yaml from "./helpers/lone-surrogate-keys.yaml";
import * as ownDefault from "./helpers/lone-surrogate-keys-own-default.json";
import * as reExported from "./helpers/lone-surrogate-keys-re-exporter.js";
import * as both from "./helpers/lone-surrogate-keys-both.js";
import * as namespaceExporter from "./helpers/lone-surrogate-keys-namespace-exporter.js";
import defer * as deferred from "./helpers/lone-surrogate-keys.json";
import * as manyNames from "./helpers/lone-surrogate-keys-many-names.js";
import * as emptyTwice from "./helpers/lone-surrogate-keys-empty-twice.js";
import { "\ud800\udc00" as pair } from "./helpers/lone-surrogate-keys.json";

// ES2026 §10.4.6.12 ModuleNamespaceCreate step 6 sorts the exports "according to lexicographic code unit order": the
// pair D800 DC00 (U+10000) comes before U+E000, where code point order would put it last.
const ORDER = ["a", "a\ud800", "\ud7ff", "\ud800", "\ud800\udc00", "\ud801", "\udc00", "\udc00\ud800", "\ue000", "\ufffd"];
// the keys in the order the data files write them, with their values
const VALUES = new Map([
  ["\ud800", 1],
  ["\udc00", 2],
  ["a\ud800", 3],
  ["\udc00\ud800", 4],
  ["\ud800\udc00", 5],
  ["\ud801", 6],
  ["\ufffd", 7],
  ["\ud7ff", 8],
  ["\ue000", 9],
  ["a", 10],
]);
const SOURCE_ORDER = [...VALUES.keys()];

const expectReadable = (ns, names) => {
  for (const name of names) {
    expect(name in ns).toBe(true);
    expect(Object.hasOwn(ns, name)).toBe(true);
    expect(Object.getOwnPropertyDescriptor(ns, name)).toEqual({
      value: VALUES.get(name),
      writable: true,
      enumerable: true,
      configurable: false,
    });
  }
};

const expectValues = (ns) => {
  for (const name of ORDER) {
    expect(ns[name]).toBe(VALUES.get(name));
  }
};

const JSON_ORDER = ["a", "a\ud800", "default", ...ORDER.slice(2)];
// the 16 own names of the two modules of 16 names or more, in code unit order
const OWN_16 = Array.from({ length: 16 }, (_, i) => `n${i}`).sort();

describe("data module namespaces with lone-surrogate keys", () => {
  test("a JSON module lists each key once, lone surrogates beside U+FFFD, in code unit order", () => {
    expect(Object.keys(json)).toEqual(JSON_ORDER);
    expect(Reflect.ownKeys(json)).toEqual([...JSON_ORDER, Symbol.toStringTag]);
  });

  test("a JSON module reads the value of each lone-surrogate key", () => {
    expectValues(json);
  });

  test("in, Object.hasOwn and Object.getOwnPropertyDescriptor find each lone-surrogate key of a JSON module", () => {
    expectReadable(json, ORDER);
  });

  // A guard: main already gave the default object every key; this pins that the namespace's fix leaves it so.
  test("a JSON module's default object keeps every key in the file's order", () => {
    expect(Object.keys(json.default)).toEqual(SOURCE_ORDER);
  });

  test("a JSON key named default is the default export beside lone-surrogate keys", () => {
    expect(Object.keys(ownDefault)).toEqual(["default", "\ud800", "\ufffd"]);
  });

  test("a JSON module with a key named default reads it and its lone-surrogate keys", () => {
    expect(ownDefault.default).toBe(11);
    expect(ownDefault["\ud800"]).toBe(1);
    expect(ownDefault["\ufffd"]).toBe(7);
  });

  test("a JSON module imported with type json lists its lone-surrogate keys", () => {
    expect(Object.keys(typedJson)).toEqual(JSON_ORDER);
  });

  test("a JSON module imported with type json reads its lone-surrogate keys", () => {
    expectValues(typedJson);
  });

  test("a JSON5 module lists its lone-surrogate keys in code unit order", () => {
    expect(Object.keys(json5)).toEqual(ORDER);
  });

  test("a JSON5 module reads its lone-surrogate keys", () => {
    expectValues(json5);
  });

  test("a YAML module lists each key once, lone surrogates beside U+FFFD, in code unit order", () => {
    expect(Object.keys(yaml)).toEqual(ORDER);
    expect(Reflect.ownKeys(yaml)).toEqual([...ORDER, Symbol.toStringTag]);
  });

  test("a YAML module reads the value of each lone-surrogate key", () => {
    expectValues(yaml);
  });

  test("in, Object.hasOwn and Object.getOwnPropertyDescriptor find each lone-surrogate key of a YAML module", () => {
    expectReadable(yaml, ORDER);
  });

  test("export * from a JSON module lists its lone-surrogate keys beside the module's own export", () => {
    expect(Object.keys(reExported)).toEqual(["a", "a\ud800", "own", ...ORDER.slice(2)]);
  });

  test("export * from a JSON module reads its lone-surrogate keys beside the module's own export", () => {
    expectValues(reExported);
    expect(reExported.own).toBe("own");
  });

  // A guard: main listed no lone-surrogate key at all; this pins that listing them keeps the ambiguity rule.
  test("export * from two data modules leaves out a lone-surrogate key both have", () => {
    // "\ud800" and "x" are in both modules: ambiguous, so neither is listed (ES2026 §16.2.1.13 GetModuleNamespace).
    expect("\ud800" in both).toBe(false);
    expect("x" in both).toBe(false);
  });

  test("export * from two data modules lists keys that differ only in their lone surrogate", () => {
    // "\udc00" of the second is not the first's "\ufffd"
    expect(Object.keys(both)).toEqual(["\ud801", "\udc00", "\ufffd"]);
  });

  test("export * from two data modules reads keys that differ only in their lone surrogate", () => {
    expect(both["\ud801"]).toBe(2);
    expect(both["\udc00"]).toBe(30);
    expect(both["\ufffd"]).toBe(3);
  });

  test("export * from a data module into a module of 16 names or more lists each lone-surrogate key and the empty key once", () => {
    // the module's own "" wins over the data module's; its names are searched through a table from 16 names on
    expect(Object.keys(manyNames)).toEqual(["", ...OWN_16, "\ud800", "\ufffd"]);
  });

  test("export * from a data module into a module of 16 names or more reads the module's own empty key and the lone-surrogate keys", () => {
    expect(manyNames[""]).toBe("own");
    expect(manyNames["\ud800"]).toBe(2);
    expect(manyNames["\ufffd"]).toBe(3);
  });

  test("the empty key that two export * paths reach in a module of 16 names or more is listed once", () => {
    // both paths resolve "" to the same binding of the data module, so it is not ambiguous
    expect(Object.keys(emptyTwice)).toEqual(["", ...OWN_16, "\ud800", "\ufffd"]);
  });

  // A guard: main also read "" through those paths; this pins its value now that the key is listed once.
  test("the empty key that two export * paths reach in a module of 16 names or more reads the data module's value", () => {
    expect(emptyTwice[""]).toBe(1);
  });

  // A guard: main already exported the module's own namespace; the next test checks its keys.
  test("export * as from a JSON module exports that module's namespace", () => {
    expect(namespaceExporter.data).toBe(json);
  });

  test("export * as from a JSON module lists its lone-surrogate keys", () => {
    expect(Object.keys(namespaceExporter.data)).toEqual(JSON_ORDER);
  });

  // A guard: main already gave the module's own namespace; the next test checks its keys.
  test("import() gives the module's namespace", async () => {
    const dynamic = await import("./helpers/lone-surrogate-keys.json");
    expect(dynamic).toBe(json);
  });

  test("import() gives a namespace with every lone-surrogate key", async () => {
    const dynamic = await import("./helpers/lone-surrogate-keys.json");
    expect(Object.keys(dynamic)).toEqual(JSON_ORDER);
  });

  test("a deferred namespace lists the lone-surrogate keys", () => {
    expect(Object.keys(deferred)).toEqual(JSON_ORDER);
  });

  test("a deferred namespace reads the lone-surrogate keys", () => {
    expectValues(deferred);
  });

  // A guard: main already refused the key; this pins that TOML keeps refusing it.
  test("a TOML module cannot have a lone-surrogate key", async () => {
    await expect(import("./helpers/lone-surrogate-key.toml")).rejects.toThrow(SyntaxError);
    await expect(import("./helpers/lone-surrogate-key.toml")).rejects.toThrow(/Unicode escape must be a Unicode scalar value/);
  });

  // A guard: main already imported such a key by name; this pins that only a lone surrogate is refused (§16.2.1.1).
  test("a named import of a key that is a well-formed surrogate pair reads its value", () => {
    expect(pair).toBe(5);
  });
});
