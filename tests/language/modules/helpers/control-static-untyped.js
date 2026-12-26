// A static import whose specifier holds U+0001 and then a type's name: no attribute, so no type (#3116).
import note from "./note.txt\x01text";
export { note };
