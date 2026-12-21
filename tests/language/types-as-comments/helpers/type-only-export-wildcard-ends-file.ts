// What this module exports is `kept` alone. Its last statement is a type-only
// wildcard with no `;` after its module path, which names no file.
export const kept = 1;

export type * from "./nonexistent-shapes.js"
