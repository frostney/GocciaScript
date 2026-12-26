// Exports its own deferred namespace, and its evaluation throws.
import defer * as self from "./throws.js";
export { self as c };
export const value = 1;
throw new Error("throws.js evaluated");
