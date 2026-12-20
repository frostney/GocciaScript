/*---
description: type-only module syntax is parsed correctly and preserves runtime behavior
features: [types-as-comments]
---*/

import { runtimeValue, type MissingValueType } from "./helpers/type-only-side-effect.js";
import { type PhantomType } from "./helpers/type-only-only-side-effect.js";
import { type as kind } from "./helpers/type-value-export.js";
import { value } from "./helpers/mixed-type-export.js";
import { kind as exportedKind } from "./helpers/type-renamed-export.js";
import { answer } from "./helpers/exported-interface.js";
import type * as MissingNamespace from "./helpers/nonexistent-namespace.js";

// None of these modules exists. Each statement is erased whole, so this file
// loads without trying to resolve any of them.
export type { MissingValueType } from "./helpers/nonexistent-re-export.js";
export type * from "./helpers/nonexistent-star.js";
export type * as MissingStar from "./helpers/nonexistent-star.js";
import type { Foo } from "./nonexistent.js";
export type { Bar };

// Without ASI no statement ends at a line break, so what follows `export type`
// may be on the next line: an alias's name, or a specifier list.
export type
NextLineAlias = string;
export type
{ NextLineName };

// A type-only import or export belongs at the top level, as a value one does:
// inside a block or a function body it is a SyntaxError at its keyword, as tsc
// reports it (scripts/test-cli-parser.ts checks the nested forms).
test("import type and export type at the top level are skipped", () => {
  expect(typeof Foo).toBe("undefined");
  expect(typeof Bar).toBe("undefined");
});

test("mixed import keeps runtime bindings and skips type-only bindings", () => {
  expect(runtimeValue).toBe(7);
});

test("type-only named import still loads the module at runtime", () => {
  expect(globalThis.__typeOnlyNamedImportLoaded).toBe(1);
});

test("mixed export keeps value exports and skips type-only bindings", () => {
  expect(value).toBe(1);
});

test("type named binding can still be imported as a value", () => {
  expect(kind).toBe(7);
});

test("type named export can still be re-exported as a value binding", () => {
  expect(exportedKind).toBe(9);
});

test("export interface is skipped while value exports remain available", () => {
  expect(answer).toBe(42);
});

test("type-only namespace imports and type-only re-exports load nothing", () => {
  expect(typeof MissingNamespace).toBe("undefined");
  expect(typeof MissingStar).toBe("undefined");
});

test("type declarations in a block or a switch case bind nothing", () => {
  {
    type InBlock = number;
    interface AlsoInBlock {}
    expect(typeof InBlock).toBe("undefined");
    expect(typeof AlsoInBlock).toBe("undefined");
  }
  const kind = 1;
  switch (kind) {
    case 1:
      type InCase = string;
      expect(typeof InCase).toBe("undefined");
      break;
  }
});

test("without ASI an exported type alias's name may be on the line after the keyword", () => {
  expect(typeof NextLineAlias).toBe("undefined");
});

test("without ASI a type-only specifier list may be on the line after export type", () => {
  expect(typeof NextLineName).toBe("undefined");
});
