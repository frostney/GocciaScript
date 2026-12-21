/*---
description: A type-only export is read as an export form and then erased, so it binds and loads nothing
features: [types-as-comments]
---*/

// `export` is only valid at module scope, so the forms are declared here
// rather than inside their tests. A module path that says "nonexistent" names
// no file: a type-only export is erased whole, so nothing tries to load it.
type Shape = { sides: number };

export type { Shape };

const afterList = 1;

export type { Shape as Renamed };

const afterRenamedName = 2;

export type { Shape as default };

const afterDefaultName = 3;

export type { default as Imported } from "./helpers/nonexistent-shapes.js";

const afterImportedDefault = 4;

export type { Shape as Trailing, };

const afterTrailingComma = 5;

export type {};

const afterEmptyList = 6;

export type {} from "./helpers/nonexistent-shapes.js";

const afterEmptyReExportedList = 7;

export type { "a string name" as FromString } from "./helpers/nonexistent-shapes.js";

const afterStringNameOfAModule = 8;

export type { Shape as "an exported string name" };

const afterExportedStringName = 9;

type type = number;
export type { type };

const afterTypeNamedType = 10;

export type * as Shapes from "./helpers/nonexistent-shapes.js";

const afterNamedWildcard = 11;

export type * as "a string namespace" from "./helpers/nonexistent-shapes.js";

const afterStringNamedWildcard = 12;

export type { Circle } from "./helpers/nonexistent-shapes.js" with { "resolution-mode": "import" };

const afterResolutionMode = 13;

export type * from "./helpers/nonexistent-shapes.js" with { "resolution-mode": "require" };

const afterWildcardResolutionMode = 14;

export type { Square } from "./helpers/nonexistent-shapes.js" assert { "resolution-mode": "import" };

const afterAssertClause = 15;

export type {
  Shape
  as
  Wrapped
}
from
"./helpers/nonexistent-shapes.js"
;

const afterWrappedList = 16;

export type *
as
WrappedShapes
from
"./helpers/nonexistent-shapes.js"
;

const afterWrappedWildcard = 17;

export /* 1 */ type /* 2 */ { /* 3 */ Shape /* 4 */ as /* 5 */ Commented /* 6 */ } /* 7 */ from /* 8 */ "./helpers/nonexistent-shapes.js" /* 9 */;

const afterCommentedList = 18;

export /* 1 */ type /* 2 */ * /* 3 */ as /* 4 */ CommentedShapes /* 5 */ from /* 6 */ "./helpers/nonexistent-shapes.js" /* 7 */;

const afterCommentedWildcard = 19;

export type { Missing };

const afterNameWithNoDeclaration = 20;

// TypeScript's checker, not its parser, reports the next seven: an inner
// `type` modifier, attributes other than `resolution-mode` (a `type`
// attribute, a key the loader does not read, a key written twice and no key
// at all), a name exported twice and a string as a local name. The names of a
// type-only export are no bindings and it loads no module, so none of them is
// an error here.
export type { type Shape as Inner };

const afterInnerTypeModifier = 21;

export type { Triangle } from "./helpers/nonexistent-shapes.json" with { type: "json" };

const afterTypeAttribute = 22;

export type { Shape as Twice, Shape as Twice };

const afterRepeatedName = 23;

export type { "a local string name" as Local };

const afterLocalStringName = 24;

export type * from "./helpers/nonexistent-shapes.js" with { mode: "import" };

const afterAttributeTheLoaderDoesNotRead = 26;

export type { Hexagon } from "./helpers/nonexistent-shapes.json" with { type: "json", type: "json" };

const afterRepeatedAttribute = 27;

export type * from "./helpers/nonexistent-shapes.js" with {};

const afterEmptyAttributes = 28;

// These two modules exist: the first counts its evaluations and the second
// throws when it is evaluated.
export type { Sentinel } from "./helpers/type-only-export-target.js";
export type * from "./helpers/type-only-export-target.js";
export type * as Target from "./helpers/type-only-export-target.js";
export type * from "./helpers/type-only-export-throws.js";

const afterModulesThatExist = 25;

describe("type-only exports", () => {
  test("a specifier list is erased", () => {
    expect(afterList).toBe(1);
  });

  test("a renamed specifier is erased", () => {
    expect(afterRenamedName).toBe(2);
  });

  test("a specifier exported as default is erased", () => {
    expect(afterDefaultName).toBe(3);
  });

  test("a module's default re-exported under a name is erased", () => {
    expect(afterImportedDefault).toBe(4);
  });

  test("a specifier list may end in a comma", () => {
    expect(afterTrailingComma).toBe(5);
  });

  test("a specifier list may be empty", () => {
    expect(afterEmptyList).toBe(6);
  });

  test("a re-exported specifier list may be empty", () => {
    expect(afterEmptyReExportedList).toBe(7);
  });

  test("a string may name what a module exports", () => {
    expect(afterStringNameOfAModule).toBe(8);
  });

  test("a string may be the exported name", () => {
    expect(afterExportedStringName).toBe(9);
  });

  test("a specifier list may name a type called type", () => {
    expect(afterTypeNamedType).toBe(10);
  });

  test("a named wildcard is erased", () => {
    expect(afterNamedWildcard).toBe(11);
  });

  test("a string may name a wildcard", () => {
    expect(afterStringNamedWildcard).toBe(12);
  });

  test("a resolution-mode attribute after a specifier list's module path is erased", () => {
    expect(afterResolutionMode).toBe(13);
  });

  test("a resolution-mode attribute after a wildcard's module path is erased", () => {
    expect(afterWildcardResolutionMode).toBe(14);
  });

  test("an assert clause on the line of the module path is erased", () => {
    expect(afterAssertClause).toBe(15);
  });

  test("without ASI a specifier list export may be wrapped at each of its tokens", () => {
    expect(afterWrappedList).toBe(16);
  });

  test("without ASI a wildcard export may be wrapped at each of its tokens", () => {
    expect(afterWrappedWildcard).toBe(17);
  });

  test("comments may come between the tokens of a specifier list export", () => {
    expect(afterCommentedList).toBe(18);
  });

  test("comments may come between the tokens of a wildcard export", () => {
    expect(afterCommentedWildcard).toBe(19);
  });

  test("a name with no declaration is not looked up", () => {
    expect(afterNameWithNoDeclaration).toBe(20);
  });

  test("an inner type modifier is erased with its list", () => {
    expect(afterInnerTypeModifier).toBe(21);
  });

  test("a type attribute is read and not acted on", () => {
    expect(afterTypeAttribute).toBe(22);
  });

  test("a name exported twice is not a duplicate export", () => {
    expect(afterRepeatedName).toBe(23);
  });

  test("a string may be a local name without a module to come from", () => {
    expect(afterLocalStringName).toBe(24);
  });

  test("an attribute the loader does not read is read and not acted on", () => {
    expect(afterAttributeTheLoaderDoesNotRead).toBe(26);
  });

  test("an attribute written twice is not a duplicate attribute", () => {
    expect(afterRepeatedAttribute).toBe(27);
  });

  test("the braces of the attributes may be empty", () => {
    expect(afterEmptyAttributes).toBe(28);
  });

  test("the names of a specifier list are not bound", () => {
    expect(typeof Renamed).toBe("undefined");
    expect(typeof Imported).toBe("undefined");
    expect(typeof Missing).toBe("undefined");
  });

  test("the name of a wildcard is not bound", () => {
    expect(typeof Shapes).toBe("undefined");
    expect(typeof Target).toBe("undefined");
  });

  test("a module named after from is not evaluated", () => {
    expect(afterModulesThatExist).toBe(25);
    expect(globalThis.__typeOnlyExportTargetLoads).toBe(undefined);
  });
});
