// What this module exports is `first` and `second`: every other export is
// type-only. The module path names no file.
type Shape = { sides: number }

export const first = 1

export type
{ Shape }

export type
{ Shape as Renamed, Shape as default }

export type
* from "./nonexistent-shapes.js"

export type
* as Shapes from "./nonexistent-shapes.js"

export const second = 2
