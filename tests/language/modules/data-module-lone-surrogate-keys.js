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

  test("a JSON module's default object keeps every key in the file's order", () => {
    expect(Object.keys(json.default)).toEqual(SOURCE_ORDER);
  });

  test("a JSON key named default is the default export beside lone-surrogate keys", () => {
    expect(Object.keys(ownDefault)).toEqual(["default", "\ud800", "\ufffd"]);
    expect(ownDefault.default).toBe(11);
    expect(ownDefault["\ud800"]).toBe(1);
    expect(ownDefault["\ufffd"]).toBe(7);
  });

  test("a JSON module imported with type json lists and reads its lone-surrogate keys", () => {
    expect(Object.keys(typedJson)).toEqual(JSON_ORDER);
    expectValues(typedJson);
  });

  test("a JSON5 module lists and reads its lone-surrogate keys", () => {
    expect(Object.keys(json5)).toEqual(ORDER);
    expectValues(json5);
  });

  test("a YAML module lists each key once, lone surrogates beside U+FFFD, in code unit order", () => {
    expect(Object.keys(yaml)).toEqual(ORDER);
    expect(Reflect.ownKeys(yaml)).toEqual([...ORDER, Symbol.toStringTag]);
  });

  test("a YAML module reads the value of each lone-surrogate key", () => {
    expectValues(yaml);
    expectReadable(yaml, ORDER);
  });

  test("export * from a JSON module carries its lone-surrogate keys beside the module's own export", () => {
    const order = ["a", "a\ud800", "own", ...ORDER.slice(2)];
    expect(Object.keys(reExported)).toEqual(order);
    expectValues(reExported);
    expect(reExported.own).toBe("own");
  });

  test("export * from two data modules leaves out a key both have and keeps keys that differ in their lone surrogate", () => {
    // "\ud800" and "x" are in both modules: ambiguous, so neither is listed (ES2026 §16.2.1.13 GetModuleNamespace).
    // "\udc00" of the second is not the first's "\ufffd".
    expect(Object.keys(both)).toEqual(["\ud801", "\udc00", "\ufffd"]);
    expect(both["\ud801"]).toBe(2);
    expect(both["\udc00"]).toBe(30);
    expect(both["\ufffd"]).toBe(3);
    expect("\ud800" in both).toBe(false);
  });

  test("export * as from a JSON module exports that module's namespace", () => {
    expect(namespaceExporter.data).toBe(json);
    expect(Object.keys(namespaceExporter.data)).toEqual(JSON_ORDER);
  });

  test("import() gives the namespace with every lone-surrogate key", async () => {
    const dynamic = await import("./helpers/lone-surrogate-keys.json");
    expect(dynamic).toBe(json);
    expect(Object.keys(dynamic)).toEqual(JSON_ORDER);
  });

  test("a deferred namespace lists and reads the lone-surrogate keys", () => {
    expect(Object.keys(deferred)).toEqual(JSON_ORDER);
    expectValues(deferred);
  });

  test("a TOML module cannot have a lone-surrogate key", async () => {
    await expect(import("./helpers/lone-surrogate-key.toml")).rejects.toThrow(SyntaxError);
  });
});
