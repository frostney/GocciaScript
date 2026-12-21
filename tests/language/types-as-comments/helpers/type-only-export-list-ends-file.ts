// What this module exports is `kept` alone. Its last statement is a type-only
// specifier list with no `;` after it.
type Shape = { sides: number };

export const kept = 1;

export type { Shape }
