/*---
description: >
  A string import or export name is an ordinary name whatever its text (#3660): "*namespace*",
  "*defernamespace*" and "*source*" give the binding exported under that name, as imports, re-exports, local
  exports of imported bindings and `export * as` names, beside a namespace import and a deferred namespace import
  of the same module. "*default*" and "" are ordinary names too, "" also as the name of `export * as`. tests/language/modules/source-phase-experimental/import-kind-names.js
  covers a source phase import beside them.
features: [modules, namespace-imports, import-defer]
---*/

import { "*namespace*" as a, "*defernamespace*" as b, "*source*" as c, "*default*" as e, "" as empty }
  from "./helpers/import-kind-names/names.js";
import * as ns from "./helpers/import-kind-names/names.js";
import defer * as dns from "./helpers/import-kind-names/names.js";
import {
  n, d, s,
  "*namespace*" as rn, "*defernamespace*" as rd, "*source*" as rs, "*default*" as re, "" as rempty,
  "*defernamespace*renamed" as chained,
} from "./helpers/import-kind-names/re-exporter.js";
import {
  "*defernamespace*" as la, "*namespace*" as ls, "*source*" as lns, deferred as ldns,
} from "./helpers/import-kind-names/locals.js";
import {
  "*namespace*" as starNs, "*defernamespace*" as starDns, "*source*" as starSrc,
} from "./helpers/import-kind-names/re-exporter-star.js";
import { "" as starEmpty } from "./helpers/import-kind-names/re-exporter-star-empty.js";
import * as starEmptyNs from "./helpers/import-kind-names/re-exporter-star-empty.js";

describe("string names that spell the texts of import kinds", () => {
  test("imports give the binding exported under the name", () => {
    expect(a).toBe(41);
    expect(b).toBe(42);
    expect(c).toBe(43);
    expect(e).toBe(41);
    expect(empty).toBe(42);
  });

  test("a namespace import and a deferred namespace import of the same module stay namespaces", () => {
    expect(typeof ns).toBe("object");
    expect(ns).not.toBe(dns);
    expect(Object.keys(ns)).toEqual(["", "*default*", "*defernamespace*", "*namespace*", "*source*"]);
    expect(ns["*namespace*"]).toBe(41);
    expect(ns["*defernamespace*"]).toBe(42);
    expect(ns["*source*"]).toBe(43);
    expect(dns["*source*"]).toBe(43);
  });

  test("re-exports give the binding exported under the name", () => {
    expect(n).toBe(41);
    expect(d).toBe(42);
    expect(s).toBe(43);
    expect(rn).toBe(41);
    expect(rd).toBe(42);
    expect(rs).toBe(43);
    expect(re).toBe(41);
    expect(rempty).toBe(42);
    expect(chained).toBe(43);
  });

  test("export * as a name gives the module's namespace under that name", () => {
    expect(starNs).toBe(ns);
    expect(starDns).toBe(ns);
    expect(starSrc).toBe(ns);
  });

  test("export * as \"\" exports the namespace under the empty name, not every name of the module", () => {
    expect(starEmpty).toBe(ns);
    expect(Object.keys(starEmptyNs)).toEqual([""]);
  });

  test("local exports of imported bindings keep each binding", () => {
    expect(la).toBe(41);
    expect(ls).toBe(43);
    expect(lns).toBe(ns);
    expect(ldns).toBe(dns);
  });
});
