// A plain script that an import would load only for its side effect: refused
// as a .cjs file all the same (cjs-import-refusals.js), and read as text or
// bytes without running (cjs-typed-imports.js).
globalThis.__cjsSideEffectLoaded = true;
