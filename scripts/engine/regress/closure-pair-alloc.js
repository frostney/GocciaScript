// Closures made hot: no captures, parent locals and the parent's own upvalues, sixteen and seventeen captures,
// captures shared and changed after the closure is made, arrow this, generator and async closures, name and
// length, and enough garbage per round that collections fall between a closure's captures and its cells.
let bad = 0;
function check(label, got, want) {
  if (got !== want) { bad++; if (bad < 10) console.log("bad " + label + " got " + String(got) + " want " + String(want)); }
}
function outer(a, b) {
  let shared = a;
  const inc = () => ++shared, get = () => shared;
  function mid(c) { return x => a + "/" + b + "/" + c + "/" + x + "/" + shared; }
  return { inc, get, mid, none: function named(p, q, r) { return 3; } };
}
function many(v) {
  const a0 = v, a1 = v + 1, a2 = v + 2, a3 = v + 3, a4 = v + 4, a5 = v + 5, a6 = v + 6, a7 = v + 7, a8 = v + 8,
    a9 = v + 9, a10 = v + 10, a11 = v + 11, a12 = v + 12, a13 = v + 13, a14 = v + 14, a15 = v + 15, a16 = v + 16;
  const f16 = () => [a0, a1, a2, a3, a4, a5, a6, a7, a8, a9, a10, a11, a12, a13, a14, a15].join(",");
  const f17 = () => f16() + "," + a16;
  return [f16, f17];
}
const host = { val: 7, make() { return () => this.val; } };
function gens(n) { function* g() { yield n; yield n + 1; } async function h() { return n; } return [g, h]; }
let junk = [];
for (let round = 0; round < 5000; round++) {
  for (let k = 0; k < 20; k++) junk.push({ k, s: "x" + k });
  if (junk.length > 2000) junk = [];
  const o = outer(round, 2);
  check("get", o.get(), round); o.inc(); check("shared", o.get(), round + 1);
  const m = o.mid(3); check("mid", m(4), round + "/2/3/4/" + (round + 1));
  o.inc(); check("mid sees change", m(0), round + "/2/3/0/" + (round + 2));
  check("name", o.none.name, "named"); check("length", o.none.length, 3); check("mid length", m.length, 1);
  const [f16, f17] = many(round);
  const want = []; for (let i = 0; i < 17; i++) want.push(round + i);
  check("16", f16(), want.slice(0, 16).join(",")); check("17", f17(), want.join(","));
  check("arrow this", host.make()(), 7);
  const [g, h] = gens(round);
  check("generator", [...g()].join(","), round + "," + (round + 1));
  check("async kind", h() instanceof Promise, true);
  check("generator proto", Object.getPrototypeOf(g) === Object.getPrototypeOf(function* () {}), true);
  check("arrow no prototype", (() => 1).hasOwnProperty("prototype"), false);
  const arrow = x => x + round; let notCtor = "";
  try { new arrow(1); } catch (e) { notCtor = e instanceof TypeError ? "TypeError" : "other"; }
  check("arrow not a constructor", notCtor, "TypeError"); check("arrow works", arrow(1), round + 1);
  check("arrow prototype read", arrow.prototype, undefined); check("arrow prototype in", "prototype" in arrow, false);
  arrow.prototype = 5; check("arrow prototype set", Object.getOwnPropertyDescriptor(arrow, "prototype").enumerable, true);
}
console.log(bad === 0 ? "ok" : "bad " + bad);
