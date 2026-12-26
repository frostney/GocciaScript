// A static JSON import whose specifier holds U+0001: the whole name, so no file of that name (#3116).
import data from "./config.json\x01json" with { type: "json" };
export { data };
