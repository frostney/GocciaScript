/*---
description: >
  A string import name that spells the text the engine once held for a source phase import is an ordinary name
  (#3660): beside a source phase import of the same module, "*source*" gives the binding exported under it, and the
  source phase import still gives the module's source.
features: [modules, source-phase-imports]
---*/

import source namesSource from "../helpers/import-kind-names/names.js";
import { "*source*" as c, "*namespace*" as a } from "../helpers/import-kind-names/names.js";
import { "*source*" as rs } from "../helpers/import-kind-names/re-exporter.js";

describe("a string name that spells the source phase's text", () => {
  test("is the binding exported under it, beside a source phase import", () => {
    expect(c).toBe(43);
    expect(a).toBe(41);
    expect(rs).toBe(43);
    expect(Object.prototype.toString.call(namesSource)).toBe("[object ModuleSource]");
  });
});
