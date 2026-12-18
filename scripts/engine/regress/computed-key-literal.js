// Object literals with computed keys, run hot: symbol, string, number and numeric-string keys, a computed
// "__proto__" (an own property, not the prototype), a key whose toString runs once and in order, a key whose
// toString throws, a later computed key replacing a getter of the same name, and a generator method on a symbol.
let bad = 0;
function check(label, got, want) {
  if (got !== want) { bad++; if (bad < 10) console.log("bad " + label + " got " + String(got) + " want " + String(want)); }
}
const sym = Symbol("k");
let order = "";
const keyObj = { toString() { order += "k"; return "fromObj"; } };
const thrower = { toString() { throw new Error("key"); } };
function make(i, name) {
  return { [sym]: i, [name]: i + 1, [i % 7]: "n", ["1" + i % 3]: "s", ["__proto__"]: "own", [keyObj]: (order += "v", 9) };
}
function gen(data) { return { *[Symbol.iterator]() { for (const d of data) yield d * 2; } }; }
function override(i) { return { get x() { return "getter"; }, ["x"]: i }; }
for (let round = 0; round < 4000; round++) {
  order = "";
  const o = make(round, "p" + (round % 5));
  check("symbol", o[sym], round);
  check("string", o["p" + (round % 5)], round + 1);
  check("number", o[round % 7], "n");
  check("numeric string", o["1" + round % 3], "s");
  check("proto own", Object.getOwnPropertyDescriptor(o, "__proto__").value, "own");
  check("proto kept", Object.getPrototypeOf(o), Object.prototype);
  check("toString order", order, "kv");
  check("toString key", o.fromObj, 9);
  check("enumerable", Object.getOwnPropertyDescriptor(o, sym).enumerable, true);
  let threw = "";
  try { const t = { [thrower]: 1 }; } catch (e) { threw = e.message; }
  check("throwing key", threw, "key");
  const g = gen([round, 1]); let sum = 0; for (const v of g) sum += v;
  check("generator method", sum, round * 2 + 2);
  check("method name", Object.getOwnPropertyDescriptor(g, Symbol.iterator).value.name, "[Symbol.iterator]");
  const ov = override(round);
  check("override", ov.x, round);
  check("override data", "value" in Object.getOwnPropertyDescriptor(ov, "x"), true);
}
console.log(bad === 0 ? "ok" : "bad " + bad);
