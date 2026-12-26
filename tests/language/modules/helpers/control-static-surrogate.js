// A static import whose specifier holds a lone surrogate names no host file (#3116, ADR 0360).
import * as ns from "./math-utils.js\ud800";
export { ns };
