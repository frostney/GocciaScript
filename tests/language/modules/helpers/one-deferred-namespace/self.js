// A module that exports its own deferred namespace (#3013). "c" is an indirect export, resolved after the local
// ones, so the deferred namespace is asked for while this module's namespace is being made.
export const z = 1;
export const y = 2;
export const m = 3;
import defer * as self from "./self.js";
export { self as c };
export const a = 4;
export const b = 5;
