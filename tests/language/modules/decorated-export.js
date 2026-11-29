/*---
description: >
  A class's decorators may come before or after `export` and `export default`,
  but not on both sides (proposal-decorators, ExportDeclaration)
features: [modules, decorators]
---*/

import {
  After,
  AfterReplaced,
  Before,
  BeforeReplaced,
  TwiceBefore,
  decoratedNames,
  localAfterReplaced,
  localBeforeReplaced,
} from "./helpers/decorated-exports.js";
import AfterDefault, {
  decoratedNames as afterDefaultNames,
  localAfterDefault,
} from "./helpers/decorated-default-after.js";
import AfterAnonymous, {
  decoratedNames as afterAnonymousNames,
} from "./helpers/decorated-default-after-anonymous.js";
import BeforeAnonymous, {
  decoratedNames as beforeAnonymousNames,
} from "./helpers/decorated-default-before.js";
import BeforeDefault, {
  decoratedNames as beforeDefaultNames,
  localBeforeDefault,
} from "./helpers/decorated-default-before-named.js";

describe("decorators and export", () => {
  test("decorators after or before export decorate the exported class", () => {
    expect(decoratedNames).toEqual(["After", "Before", "TwiceBefore", "TwiceBefore"]);
    expect(typeof After).toBe("function");
    expect(typeof Before).toBe("function");
    expect(typeof TwiceBefore).toBe("function");
  });

  test("a class decorator's replacement is the exported and the local binding", () => {
    expect(AfterReplaced.replaced).toBe(true);
    expect(BeforeReplaced.replaced).toBe(true);
    expect(localAfterReplaced()).toBe(AfterReplaced);
    expect(localBeforeReplaced()).toBe(BeforeReplaced);
  });

  test("export default @dec class Name {} declares Name", () => {
    expect(afterDefaultNames).toEqual(["AfterDefault"]);
    expect(localAfterDefault()).toBe(AfterDefault);
    expect(AfterDefault.name).toBe("AfterDefault");
  });

  test("export default @dec class {} is an anonymous default class", () => {
    expect(afterAnonymousNames).toEqual(["default"]);
    expect(AfterAnonymous.name).toBe("default");
  });

  test("@dec export default class decorates the default class", () => {
    expect(beforeAnonymousNames).toEqual(["default"]);
    expect(BeforeAnonymous.replaced).toBe(true);
    expect(beforeDefaultNames).toEqual(["BeforeDefault"]);
    expect(BeforeDefault.replaced).toBe(true);
    expect(localBeforeDefault()).toBe(BeforeDefault);
  });

  test("decorators on both sides of export are a SyntaxError", async () => {
    await expect(import("../../../fixtures/modules/decorators-both-sides-of-export.js")).rejects.toThrow(SyntaxError);
    await expect(import("../../../fixtures/modules/decorators-both-sides-of-export-default.js")).rejects.toThrow(SyntaxError);
  });

  test("decorators before export apply only to a class declaration", async () => {
    await expect(import("../../../fixtures/modules/decorators-before-export-variable.js")).rejects.toThrow(SyntaxError);
    await expect(import("../../../fixtures/modules/decorators-before-export-default-expression.js")).rejects.toThrow(SyntaxError);
  });
});
