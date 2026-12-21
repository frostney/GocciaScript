// What this module exports is `kept` alone: every other export is type-only.
// The module path names no file.
type Shape = { sides: number };

export const kept = 1;

export type { Shape };
export type { Shape as Renamed };
export type { Circle } from "./nonexistent-shapes.js";
export type * from "./nonexistent-shapes.js";
export type * as Shapes from "./nonexistent-shapes.js";
export type * as default from "./nonexistent-shapes.js";
