// Exports its own deferred namespace; first reached in a graph that fails to link (link-fails.js).
import defer * as self from "./after-failed-link.js";
export { self as c };
export const name = "after";
