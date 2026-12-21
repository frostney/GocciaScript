// What this module exports is `first` and `second`: every other export is
// type-only, and the `with` clause of each starts on the line after its
// module path. The module path names no file.
export const first = 1

export type { Shape } from "./nonexistent-shapes.json"
with { type: "json" }

export type * from "./nonexistent-shapes.json"
with { type: "json" }

export const second = 2
