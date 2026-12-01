// .cjs names CommonJS whatever the file holds, so an import refuses this
// file before reading it, though it is ES module syntax (cjs-import-refusals.js).
// A text or bytes import reads it without running it (cjs-typed-imports.js).
globalThis.__cjsModuleSyntaxLoaded = true;
export const value = 1;
