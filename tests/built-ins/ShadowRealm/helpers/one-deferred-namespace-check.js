// Run in a ShadowRealm: every way of reaching the realm's own record's deferred namespace gives one object.
import defer * as d from "./one-deferred-namespace-self.js";
import * as ns from "./one-deferred-namespace-self.js";
const again = await import.defer("./one-deferred-namespace-self.js");
export const ok = d === again && d.c === d && d.c.c === d && ns.c === d && ns !== d;
