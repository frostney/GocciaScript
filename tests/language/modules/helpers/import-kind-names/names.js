// Export names that spell the texts the engine once held for the kinds of import (#3660), and the other names
// with a meaning of their own to the module record: the default binding's local name and the empty name.
const x = 41;
const y = 42;
const z = 43;
export { x as "*namespace*", y as "*defernamespace*", z as "*source*", x as "*default*", y as "" };
