// Local exports of imported bindings become indirect exports that keep the import's name or kind
// (16.2.1.7.1 step 10): each name below must keep its own binding.
import { "*namespace*" as a, "*source*" as s } from "./names.js";
import * as ns from "./names.js";
import defer * as dns from "./names.js";
export { a as "*defernamespace*", s as "*namespace*", ns as "*source*", dns as "deferred" };
