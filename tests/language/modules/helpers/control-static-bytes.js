// A static bytes import whose specifier holds U+0001: the whole name, so no file of that name (#3116).
import data from "./asset.bin\x01bytes" with { type: "bytes" };
export { data };
