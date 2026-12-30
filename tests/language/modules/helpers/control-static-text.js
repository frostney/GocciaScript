// The same specifier with a text attribute: still the whole specifier, and no file of that name (#3116).
import note from "./note.txt\x01json" with { type: "text" };
export { note };
