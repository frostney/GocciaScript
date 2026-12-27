/*---
description: >
  A Script's static imports (GocciaScript runs them as a module of their own before the Script) take a string
  import name that spells the text of an import kind as an ordinary name (#3660), beside a namespace import of the
  same module.
features: [modules, namespace-imports]
---*/

import { "*namespace*" as a, "*defernamespace*" as b, "*source*" as c } from "../helpers/import-kind-names/names.js";
import * as ns from "../helpers/import-kind-names/names.js";
import { n, "*source*" as rs } from "../helpers/import-kind-names/re-exporter.js";

const topLevelThis = this;

describe("a Script's static imports of names that spell import kinds", () => {
  test("give the binding exported under each name", () => {
    expect(a).toBe(41);
    expect(b).toBe(42);
    expect(c).toBe(43);
    expect(n).toBe(41);
    expect(rs).toBe(43);
    expect(ns["*namespace*"]).toBe(41);
  });

  test("the file runs as a Script", () => {
    expect(topLevelThis).toBe(globalThis);
  });
});
