/*---
description: >
  A module namespace lists its export names in code unit order, so a name that starts above U+FFFF (a surrogate pair)
  comes before one that starts in U+E000 to U+FFFF, and every listed name can be read.
features: [modules, namespace-imports]
---*/

import * as source from "./helpers/namespace-order-source.js";
import * as reExported from "./helpers/namespace-order-re-exporter.js";
import * as data from "./helpers/namespace-order.json";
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
    expect(Object.getOwnPropertyDescriptor(ns, name).enumerable).toBe(true);
    expect(Reflect.has(ns, name)).toBe(true);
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
    const order = ["a", "default", "z", "𝒳", "😀", "\uE000", "ｆ", "\uFFFD!"];
    expect(Object.keys(data)).toEqual(order);
    expectReadable(data, order);
    for (const name of ORDER) {
      expect(data[name]).toBe(VALUES[name]);
    }
  });

  test("a deferred namespace has the same order and reads the same values", () => {
    expect(Object.keys(deferred)).toEqual(ORDER);
    for (const name of ORDER) {
      expect(deferred[name]).toBe(VALUES[name]);
    }
  });

  test("import() gives the namespace the static import has", async () => {
    const dynamic = await import("./helpers/namespace-order-source.js");
    expect(dynamic).toBe(source);
    expect(Object.keys(dynamic)).toEqual(ORDER);
  });
});
