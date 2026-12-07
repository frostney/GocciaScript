/*---
description: >
  An imported module or JSON file that holds a raw U+FFFE or U+FFFF in its
  UTF-8 text gives the importer that code unit.
features: [modules, json-modules]
---*/

import { noncharacters } from "./helpers/raw-noncharacter-export.js";
import data from "./helpers/raw-noncharacter.json";

describe("raw noncharacters in imported files", () => {
  test("a module's string literal keeps U+FFFF and U+FFFE", () => {
    expect(noncharacters.length).toBe(2);
    expect(noncharacters.charCodeAt(0)).toBe(0xffff);
    expect(noncharacters.charCodeAt(1)).toBe(0xfffe);
  });

  test("a JSON module's string keeps U+FFFF and U+FFFE", () => {
    expect(data.noncharacters.length).toBe(2);
    expect(data.noncharacters.charCodeAt(0)).toBe(0xffff);
    expect(data.noncharacters.charCodeAt(1)).toBe(0xfffe);
  });

  test("a missing module import error keeps U+FFFF and U+FFFE in the specifier", async () => {
    let caught = null;
    try {
      await import("./missing-\uFFFF-\uFFFE.js");
    } catch (error) {
      caught = error;
    }
    expect(caught instanceof Error).toBe(true);
    expect(caught.message.includes("./missing-\uFFFF-\uFFFE.js")).toBe(true);
  });

  test("a read-denied import error keeps U+FFFF and U+FFFE in the specifier", async () => {
    let caught = null;
    try {
      await import("/outside/\uFFFF-\uFFFE.js");
    } catch (error) {
      caught = error;
    }
    expect(caught instanceof PermissionDenied).toBe(true);
    expect(caught.message.includes("/outside/\uFFFF-\uFFFE.js")).toBe(true);
  });
});
