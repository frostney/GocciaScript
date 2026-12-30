const events =
  globalThis.__gocciaImportDeferOwnSymbolsEvents ||
  (globalThis.__gocciaImportDeferOwnSymbolsEvents = []);

events.push("own-symbols-target");

export const exported = 43;
