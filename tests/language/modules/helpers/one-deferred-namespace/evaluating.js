// Asks for its own deferred namespace with import.defer() while its evaluation is under way (it waits below), and
// hands the promise to the test, which compares what it settles with against the static import's namespace.
import defer * as self from "./evaluating.js";
export const whileEvaluating = import.defer("./evaluating.js");
export const selfRef = self;
await null;
