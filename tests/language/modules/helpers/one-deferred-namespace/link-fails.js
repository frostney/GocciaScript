// Fails to link: missing.js has no export named "absent". after-failed-link.js is first linked in this graph, and
// that link is undone with it.
import { absent } from "./missing.js";
import defer * as other from "./after-failed-link.js";
export { absent, other };
