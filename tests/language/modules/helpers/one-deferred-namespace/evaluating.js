// Exports its own deferred namespace and asks for it with import.defer() while its evaluation is under way (it waits
// below), and hands the promise to the test, which compares what it settles with against the static import's
// namespace.
import defer * as self from "./evaluating.js";
export { self as c };
export const whileEvaluating = import.defer("./evaluating.js");
export const selfRef = self;
await null;
