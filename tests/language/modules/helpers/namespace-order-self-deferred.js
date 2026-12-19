// A module that exports its own deferred namespace. "own" is an indirect export and resolves after every local one,
// so that namespace is made while this module's namespace holds the six local names, not yet sorted and without "own".
export const z = "z";
export const ｆ = "fullwidth";
export const m = "m";
import defer * as self from "./namespace-order-self-deferred.js";
export { self as own };
export const a = "a";
export const 𝒳 = "script x";
export const p = "p";
