// A module that exports its own deferred namespace (#3013).
export const z = 1;
import defer * as self from "./one-deferred-namespace-self.js";
export { self as c };
export const a = 2;
