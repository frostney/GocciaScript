/*---
description: a type-only import or export specifier takes any module export name, reserved words included, and reads `type as` as TypeScript does
features: [types-as-comments]
---*/

// type-value-export.js exports only `type`, so each other name imported from
// it links only because its specifier is type-only and erased.
import { type default as DefaultType, type if as IfType, type "a-b" as StringType } from "./helpers/type-value-export.js";
import { type as } from "./helpers/type-value-export.js";
import { type as as Renamed } from "./helpers/type-value-export.js";
import { type as as as } from "./helpers/type-value-export.js";
import { type as as, type as as Erased } from "./helpers/type-value-export.js";
import { type as as as2 } from "./helpers/type-value-export.js";
import { type } from "./helpers/type-value-export.js";
// type-default-export.js does export `default`: AlsoDefault binds nothing
// because its specifier is erased
import fallback, { type default as AlsoDefault } from "./helpers/type-default-export.js";
// the re-export links only because its type-only specifiers are erased
import { typeAsValue } from "./helpers/type-reserved-word-re-export.js";

test("a reserved word after the type modifier is erased like any other name", () => {
  expect(typeof DefaultType).toBe("undefined");
  expect(typeof IfType).toBe("undefined");
  expect(typeof StringType).toBe("undefined");
  expect(typeof AlsoDefault).toBe("undefined");
  expect(fallback).toBe("the default");
});

test("type as and type as as name are type-only, binding nothing", () => {
  expect(typeof Renamed).toBe("undefined");
  expect(typeof Erased).toBe("undefined");
  expect(typeof as2).toBe("undefined");
});

test("type, alone or in type as as, imports the export named type", () => {
  expect(type).toBe(7);
  expect(as).toBe(7);
});

test("type-only re-exports of reserved words are erased, and type as name re-exports type", () => {
  expect(typeAsValue).toBe(7);
});
