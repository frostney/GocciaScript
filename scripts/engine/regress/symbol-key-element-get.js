// obj[sym] read hot through each receiver kind: own, inherited and absent keys, keys added to and deleted from a
// prototype mid-run, getters on the chain (receiver passed), proxies, typed arrays, String and arguments objects,
// a symbol whose description reads like an index, and the well-known iterator symbols on built-ins.
let bad = 0;
function check(label, got, want) {
  if (got !== want) { bad++; if (bad < 10) console.log("bad " + label + " got " + String(got) + " want " + String(want)); }
}
const s = Symbol("s"), t = Symbol("t"), one = Symbol("1"), nan = Symbol("NaN"), neg = Symbol("-0");
function get(o, k) { return o[k]; }
const proto = { [t]: "inherited" };
let seen = 0;
const withGetter = Object.create({ get [s]() { seen++; return this.tag; } });
withGetter.tag = "getter";
const proxy = new Proxy({}, { get(target, key) { return key === s ? "trapped" : undefined; } });
const ta = new Uint8Array(4); ta[s] = "ta";
const so = new String("abc"); so[s] = "str";
function args() { return arguments; }
const ao = args(1, 2); ao[s] = "args";
const idx = { [one]: "one", [nan]: "nan", [neg]: "neg", 1: "index" };
const late = Object.create(proto);
for (let round = 0; round < 4000; round++) {
  const own = { [s]: round };
  check("own", get(own, s), round);
  check("absent", get(own, t), undefined);
  const child = Object.create(proto);
  check("inherited", get(child, t), "inherited");
  child[t] = "shadow";
  check("shadowed", get(child, t), "shadow");
  if (round === 1000) proto[s] = "added";
  check("added later", get(late, s), round >= 1000 && round <= 2000 ? "added" : undefined);
  if (round === 2000) delete proto[s];
  const g0 = seen;
  check("getter", get(withGetter, s), "getter"); check("getter ran", seen, g0 + 1);
  check("proxy", get(proxy, s), "trapped");
  check("typed array", get(ta, s), "ta");
  check("string object", get(so, s), "str");
  check("arguments", get(ao, s), "args");
  check("index-like one", get(idx, one), "one");
  check("index-like nan", get(idx, nan), "nan");
  check("index-like neg", get(idx, neg), "neg");
  check("real index", get(idx, 1), "index");
  check("array iterator", get([], Symbol.iterator), Array.prototype[Symbol.iterator]);
  check("map iterator", get(new Map(), Symbol.iterator), Map.prototype[Symbol.iterator]);
  check("no async iterator", get([], Symbol.asyncIterator), undefined);
  check("toStringTag", get(new Map(), Symbol.toStringTag), "Map");
  const dict = {}; for (let i = 0; i < 40; i++) dict["k" + i] = i; delete dict.k3; dict[s] = "dict";
  check("dictionary", get(dict, s), "dict");
}
console.log(bad === 0 ? "ok" : "bad " + bad);
