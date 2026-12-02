// Fixture module for import-value-own-module-record.js: module state a realm
// can observe.
let count = 0;
export const bump = () => ++count;
export const marker = () => globalThis.__importValueRealmMarker;
