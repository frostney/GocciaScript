// Each type-only specifier names an export the module does not have, so the
// re-export links only when every one of them is erased.
export { type default as DefaultType, type if, type as, type as as Renamed, type "a-b" as StringType } from "./type-value-export.js";
export { type as typeAsValue } from "./type-value-export.js";
export { type as "x" } from "./type-value-export.js";
