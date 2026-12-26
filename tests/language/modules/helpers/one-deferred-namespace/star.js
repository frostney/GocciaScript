// Its deferred namespace is reached through export * (star-source.js exports it) and through a named export.
export * from "./star-source.js";
import defer * as self from "./star.js";
export { self as named };
export const own = "own";
