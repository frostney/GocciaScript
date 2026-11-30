// A plain script that an import would load only for its side effect: refused
// as a .cjs file all the same (cjs-import-refusals.js).
globalThis.__cjsSideEffectLoaded = true;
