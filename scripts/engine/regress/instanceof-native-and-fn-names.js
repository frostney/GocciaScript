// instanceof a native constructor reads its prototype property through a cached slot while Function.prototype's
// @@hasInstance applies, and a method named from a computed key is named by compiled code. Checked hot: native
// constructors against instances, plain objects, primitives and proxies; an own @@hasInstance defined on one and
// removed; a native constructor's prototype changed and restored; natives without a prototype property; and names
// from symbols (with and without a description), strings, numbers, getters, setters, class members and a key
// whose conversion throws.
let bad = 0;
function check(label, got, want) {
  if (got !== want) { bad++; if (bad < 10) console.log("bad " + label + " got " + got + " want " + want); }
}
const p = Promise.resolve(1), m = new Map(), o = {}, arr = [];
const viaProxy = new Proxy({}, { getPrototypeOf() { return Map.prototype; } });
const fakePromise = Object.setPrototypeOf({}, Promise.prototype);
function io(x, C) { return x instanceof C; }
function ioThrows(x, C) { try { x instanceof C; return "no"; } catch (e) { return e.constructor.name; } }
for (let round = 0; round < 3000; round++) {
  check("promise", io(p, Promise), true); check("map not promise", io(m, Promise), false);
  check("map", io(m, Map), true); check("object", io(o, Object), true); check("array", io(arr, Array), true);
  check("array object", io(arr, Object), true); if (round <= 1000 || round > 1500) check("plain not map", io(o, Map), false);
  check("primitive", io(5, Number), false); check("string primitive", io("s", String), false);
  check("proxy trap", io(viaProxy, Map), true); check("set proto", io(fakePromise, Promise), true);
  check("function", io(io, Function), true);
  check("no prototype, object", ioThrows(o, Math.max), "TypeError"); check("no prototype, primitive", io(1, Math.max), false);
  check("bound", io(m, Map.bind(null)), true);
  if (round === 1000) Object.defineProperty(Map, Symbol.hasInstance, { value: () => true, configurable: true });
  if (round === 1500) delete Map[Symbol.hasInstance];
  if (round >= 1000 && round < 1500) check("own hasInstance", io(o, Map), true);
  if (round >= 1500) check("own hasInstance removed", io(o, Map), false);
  if (round === 2000) Object.setPrototypeOf(Set, { [Symbol.hasInstance]() { return true; } });
  if (round === 2500) Object.setPrototypeOf(Set, Function.prototype);
  if (round >= 2000 && round < 2500) check("proto hasInstance", io(o, Set), true);
  if (round >= 2500) check("proto restored", io(o, Set), false);
  const sym = Symbol("tag"), anon = Symbol(), k = "key" + (round % 3);
  check("iterator name", ({ *[Symbol.iterator]() {} })[Symbol.iterator].name, "[Symbol.iterator]");
  check("symbol name", ({ [sym]() {} })[sym].name, "[tag]");
  check("anonymous symbol", ({ [anon]() {} })[anon].name, "");
  check("string name", ({ [k]() {} })[k].name, k);
  check("number name", ({ [round % 5]() {} })[round % 5].name, String(round % 5));
  check("getter", Object.getOwnPropertyDescriptor({ get [k]() { return 1; } }, k).get.name, "get " + k);
  check("setter", Object.getOwnPropertyDescriptor({ set [sym](v) {} }, sym).set.name, "set [tag]");
  check("class static", (class { static [k]() {} })[k].name, k);
  check("arrow value", ({ [k]: () => 1 })[k].name, k);
  let threw = "no";
  try { ({ [{ toString() { throw new RangeError("key"); } }]() {} }); } catch (e) { threw = e.constructor.name; }
  check("key conversion throws", threw, "RangeError");
}
console.log(bad === 0 ? "ok" : "bad " + bad);
