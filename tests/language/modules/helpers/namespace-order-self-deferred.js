// A module that exports its own deferred namespace. That namespace is asked for while this module's namespace is
// still resolving its exports, with names declared before and after the re-export on both sides of it in the order.
export const z = "z";
export const ｆ = "fullwidth";
export const m = "m";
import defer * as self from "./namespace-order-self-deferred.js";
export { self as own };
export const a = "a";
export const 𝒳 = "script x";
export const p = "p";
