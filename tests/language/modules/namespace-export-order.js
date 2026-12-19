/*---
description: >
  A module namespace lists its export names in code unit order, so a name that starts above U+FFFF (a surrogate pair)
  comes before one that starts in U+E000 to U+FFFF, and every listed name can be read.
features: [modules, namespace-imports, import-defer, json-modules, runtime-modules, dynamic-import, string-literal-module-export-names]
---*/

import * as source from "./helpers/namespace-order-source.js";
import * as reExported from "./helpers/namespace-order-re-exporter.js";
import * as json from "./helpers/namespace-order.json";
import * as toml from "./helpers/namespace-order.toml";
import * as yaml from "./helpers/namespace-order.yaml";
import * as selfDeferred from "./helpers/namespace-order-self-deferred.js";
import defer * as deferred from "./helpers/namespace-order-source.js";

// ES2026 §10.4.6.12 ModuleNamespaceCreate step 6: the exports are "sorted according to lexicographic code unit
// order". The lead surrogates D835 and D83D come before E000, FF46 and FFFD.
const ORDER = ["a", "z", "𝒳", "😀", "\uE000", "ｆ", "\uFFFD!"];
const VALUES = {
  a: "ascii",
  z: "last ascii",
  "𝒳": "script x",
  "😀": "emoji",
  "\uE000": "private use",
  "ｆ": "fullwidth",
  "\uFFFD!": "replacement",
};

const expectReadable = (ns, names) => {
  for (const name of names) {
    expect(name in ns).toBe(true);
    expect(Object.hasOwn(ns, name)).toBe(true);
    expect(Object.getOwnPropertyDescriptor(ns, name)).toEqual({
      value: ns[name],
      writable: true,
      enumerable: true,
      configurable: false,
    });
  }
};

// A data module's top-level keys are its exports; a JSON module has "default" beside them.
const expectDataModule = (ns, order) => {
  expect(Object.keys(ns)).toEqual(order);
  expect(Reflect.ownKeys(ns)).toEqual([...order, Symbol.toStringTag]);
  expectReadable(ns, order);
  for (const name of ORDER) {
    expect(ns[name]).toBe(VALUES[name]);
  }
};

describe("module namespace export order", () => {
  test("a JavaScript module's names are in code unit order", () => {
    expect(Object.keys(source)).toEqual(ORDER);
    expect(Reflect.ownKeys(source)).toEqual([...ORDER, Symbol.toStringTag]);
    expect(Object.getOwnPropertyNames(source)).toEqual(ORDER);
  });

  test("every listed name of a JavaScript module can be read", () => {
    expectReadable(source, ORDER);
    for (const name of ORDER) {
      expect(source[name]).toBe(VALUES[name]);
    }
    // by a written name too: a constant key, where the loop above reads computed ones
    expect(source.𝒳).toBe("script x");
    expect(source.ｆ).toBe("fullwidth");
    expect(Object.entries(source)).toEqual(ORDER.map((name) => [name, VALUES[name]]));
  });

  test("names that come through export * keep the order with the module's own", () => {
    const order = ["a", "z", "𝒳", "𝒴", "😀", "\uE000", "ｆ", "ｇ", "\uFFFD!"];
    expect(Object.keys(reExported)).toEqual(order);
    expectReadable(reExported, order);
    expect(reExported.𝒴).toBe("script y");
    expect(reExported.ｇ).toBe("fullwidth g");
    expect(reExported.𝒳).toBe("script x");
    expect(reExported["\uE000"]).toBe("private use");
  });

  test("a JSON module's keys are in code unit order and can be read", () => {
    expectDataModule(json, ["a", "default", "z", "𝒳", "😀", "\uE000", "ｆ", "\uFFFD!"]);
  });

  test("a TOML module's keys are in code unit order and can be read", () => {
    expectDataModule(toml, ORDER);
  });

  test("a YAML module's keys are in code unit order and can be read", () => {
    expectDataModule(yaml, ORDER);
  });

  test("a deferred namespace has the same order and reads the same values", () => {
    expect(Object.keys(deferred)).toEqual(ORDER);
    expect(Reflect.ownKeys(deferred)).toEqual([...ORDER, Symbol.toStringTag]);
    expectReadable(deferred, ORDER);
    for (const name of ORDER) {
      expect(deferred[name]).toBe(VALUES[name]);
    }
  });

  test("a module's own deferred namespace, asked for while its namespace is built, lists every name in order", () => {
    // "own" is an indirect export, so it resolves after every local one: its deferred namespace is made while the
    // list holds the six local pairs, not yet sorted and without "own".
    const order = ["a", "m", "own", "p", "z", "𝒳", "ｆ"];
    const own = selfDeferred.own;
    expect(Object.keys(selfDeferred)).toEqual(order);
    expect(Object.keys(own)).toEqual(order);
    expect(Reflect.ownKeys(own)).toEqual([...order, Symbol.toStringTag]);
    expectReadable(own, order);
    expect(own.a).toBe("a");
    expect(own.z).toBe("z");
    expect(own.𝒳).toBe("script x");
    expect(own.ｆ).toBe("fullwidth");
    expect(own.own).toBe(own);
  });

  test("import() gives the namespace the static import has", async () => {
    const dynamic = await import("./helpers/namespace-order-source.js");
    expect(dynamic).toBe(source);
    expect(Object.keys(dynamic)).toEqual(ORDER);
  });
});
