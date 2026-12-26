// A type that holds U+0001 is one type, named whole in its error.
import data from "./config.json" with { type: "json\x01text" };
export { data };
