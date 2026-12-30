import defer * as ns from "./helpers/deferred-own-symbols-target.js";

describe("import defer and Object.getOwnPropertySymbols", () => {
  test("listing a deferred namespace's symbol keys evaluates its module", () => {
    globalThis.__gocciaImportDeferOwnSymbolsEvents = [];

    // [[OwnPropertyKeys]] starts with GetModuleExportsList, which evaluates a deferred module
    expect(Object.getOwnPropertySymbols(ns)).toEqual([Symbol.toStringTag]);
    expect(globalThis.__gocciaImportDeferOwnSymbolsEvents).toEqual([
      "own-symbols-target",
    ]);
    expect(ns.exported).toBe(43);
  });
});
