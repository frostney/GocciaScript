/*---
description: In module code an import or export name, a module specifier and an import attribute may be strings holding every escape strict code allows
features: [string-literal-module-export-names, import-attributes]
---*/

import {
  "a\x00b" as nul,
  "\\1" as backslashOne,
  "c\u0041" as hexA,
} from "./helpers/escaped\x2dexport-names.js";
import rawJson from "./helpers/config.json" with { "\x74ype": "byt\u0065s" };
import * as continued from "./helpers/escaped-export-\
names.js";

test("import names with escapes resolve the cooked export names", () => {
  expect([nul, backslashOne, hexA]).toEqual([1, 1, 1]);
});

test("a module specifier with a hexadecimal escape or a line continuation names the cooked path", () => {
  expect(Object.keys(continued).sort()).toEqual(["\\1", "a\x00b", "cA"].sort());
});

test("an import attribute key and value with escapes are read as type and bytes", () => {
  expect(rawJson instanceof Uint8Array).toBe(true);
  expect(rawJson[0]).toBe(123);
});
