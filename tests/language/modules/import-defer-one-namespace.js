/*---
description: >
  A module has one deferred namespace object (#3013): every way of reaching it gives the same object, its own
  re-export of it included, through cycles of two and three modules, export *, import.defer(), a module whose
  evaluation throws or is under way, and a link that failed. The ordinary namespace is another object. A ShadowRealm's
  module record has one of its own (tests/built-ins/ShadowRealm/prototype/import-value-one-deferred-namespace.js).
features: [modules, namespace-imports, import-defer, dynamic-import, top-level-await]
---*/

import defer * as d from "./helpers/one-deferred-namespace/self.js";
import * as ns from "./helpers/one-deferred-namespace/self.js";
import defer * as cycle2A from "./helpers/one-deferred-namespace/cycle2-a.js";
import * as cycle2B from "./helpers/one-deferred-namespace/cycle2-b.js";
import defer * as cycle3A from "./helpers/one-deferred-namespace/cycle3-a.js";
import defer * as cycle3B from "./helpers/one-deferred-namespace/cycle3-b.js";
import * as cycle3C from "./helpers/one-deferred-namespace/cycle3-c.js";
import defer * as star from "./helpers/one-deferred-namespace/star.js";
import * as starNs from "./helpers/one-deferred-namespace/star.js";
import { viaStar } from "./helpers/one-deferred-namespace/star-source.js";
import defer * as throwing from "./helpers/one-deferred-namespace/throws.js";
import { held } from "./helpers/one-deferred-namespace/throws-holder.js";
import { whileEvaluating, selfRef } from "./helpers/one-deferred-namespace/evaluating.js";
import defer * as evaluating from "./helpers/one-deferred-namespace/evaluating.js";

// import-defer proposal §16.2.1.13 GetModuleNamespace reads module.[[DeferredNamespace]] and creates the object only
// when it is empty; §10.4.6.12 ModuleNamespaceCreate stores it there once.
const ALL = ["a", "b", "c", "m", "y", "z"];

describe("one deferred namespace object per module", () => {
  test("a module's re-export of its own deferred namespace is that namespace", () => {
    expect(d.c).toBe(d);
    expect(d.c.c).toBe(d);
    expect(Reflect.ownKeys(d)).toEqual([...ALL, Symbol.toStringTag]);
    expect(Reflect.ownKeys(d.c)).toEqual([...ALL, Symbol.toStringTag]);
  });

  test("the ordinary namespace is another object, and its export is the deferred one", () => {
    expect(ns).not.toBe(d);
    expect(ns.c).toBe(d);
    expect(ns.c.c).toBe(d);
    expect(ns[Symbol.toStringTag]).toBe("Module");
    expect(d[Symbol.toStringTag]).toBe("Deferred Module");
  });

  test("import.defer() gives the namespace the static import gave", async () => {
    const again = await import.defer("./helpers/one-deferred-namespace/self.js");
    expect(again).toBe(d);
    expect(again.c).toBe(d);
    expect(await import("./helpers/one-deferred-namespace/self.js")).toBe(ns);
  });

  test("two modules that export each other's deferred namespace", async () => {
    expect(cycle2A.b.a).toBe(cycle2A);
    expect(cycle2B.a).toBe(cycle2A);
    expect(cycle2B.a.b.a).toBe(cycle2A);
    expect(cycle2A.b).toBe(await import.defer("./helpers/one-deferred-namespace/cycle2-b.js"));
    expect(cycle2A.b).not.toBe(cycle2B);
  });

  test("three modules in a cycle of deferred namespaces", async () => {
    expect(cycle3A.next).toBe(cycle3B);
    expect(cycle3B.next.next).toBe(cycle3A);
    expect(cycle3C.next).toBe(cycle3A);
    expect(cycle3A.next.next.next).toBe(cycle3A);
    expect(cycle3B.next).toBe(await import.defer("./helpers/one-deferred-namespace/cycle3-c.js"));
    expect(cycle3B.next).not.toBe(cycle3C);
    expect(cycle3A.next.next.name).toBe("c");
  });

  test("export * and a named export reach the same deferred namespace", async () => {
    expect(star.viaStar).toBe(star);
    expect(star.named).toBe(star);
    expect(starNs.viaStar).toBe(star);
    expect(starNs.named).toBe(star);
    expect(viaStar).toBe(star);
    expect(await import.defer("./helpers/one-deferred-namespace/star.js")).toBe(star);
    expect(Object.keys(star)).toEqual(["fromSource", "named", "own", "viaStar"]);
    expect(starNs).not.toBe(star);
  });

  test("a module whose evaluation throws keeps one deferred namespace", async () => {
    expect(held).toBe(throwing);
    expect(() => throwing.value).toThrow(Error);
    expect(() => throwing.c).toThrow(Error);
    expect(held).toBe(throwing);
    expect(await import.defer("./helpers/one-deferred-namespace/throws.js")).toBe(throwing);
    expect(await import.defer("./helpers/one-deferred-namespace/throws.js")).toBe(held);
  });

  test("a module's evaluation under way sees the deferred namespace it ends with", async () => {
    expect(await whileEvaluating).toBe(evaluating);
    expect(selfRef).toBe(evaluating);
    expect(await import.defer("./helpers/one-deferred-namespace/evaluating.js")).toBe(evaluating);
    expect(evaluating.c).toBe(evaluating);
    expect(evaluating.c.c).toBe(evaluating);
    const evaluatingNs = await import("./helpers/one-deferred-namespace/evaluating.js");
    expect(evaluatingNs).not.toBe(evaluating);
    expect(evaluatingNs.c).toBe(evaluating);
  });

  test("a link that failed leaves no second deferred namespace behind", async () => {
    for (const attempt of [1, 2]) {
      let caught;
      try {
        await import("./helpers/one-deferred-namespace/link-fails.js");
      } catch (e) {
        caught = e;
      }
      expect(caught).toBeInstanceOf(SyntaxError);
    }
    const after = await import.defer("./helpers/one-deferred-namespace/after-failed-link.js");
    expect(after.c).toBe(after);
    expect(after.c.c).toBe(after);
    expect(await import.defer("./helpers/one-deferred-namespace/after-failed-link.js")).toBe(after);
    const afterNs = await import("./helpers/one-deferred-namespace/after-failed-link.js");
    expect(afterNs).not.toBe(after);
    expect(afterNs.c).toBe(after);
  });
});
