// for (const [k, v] of map) stepped in line by compiled code (a Map's entries iterator, its entry put straight
// into the destructuring's registers), and every case the helper still takes: entries deleted, added and cleared
// during the loop, a Map that grows (its list replaced) while iterated, an empty Map, an iterator stepped again
// after its end, the array iteration intrinsics replaced (the pair made and destructured through them), and the
// same loop in a generator body.
let bad = 0;
function check(name, got, want) {
  if (got !== want) {
    bad++;
    if (bad < 10) console.log("bad " + name + ": got " + String(got) + ", want " + String(want));
  }
}

function pairs(m) { let s = ""; for (const [k, v] of m) s += k + "=" + v + ";"; return s; }
function* pairGen(m) { for (const [k, v] of m) yield k + v; }
function genJoin(m) { let s = ""; for (const x of pairGen(m)) s += x; return s; }

const small = new Map([["a", 1], ["b", 2]]);
const empty = new Map();
let rounds = 0;
for (let round = 0; round < 3000; round++) {
  check("small", pairs(small), "a=1;b=2;");
  check("empty", pairs(empty), "");
  check("gen", genJoin(small), "a1b2");
  check("gen empty", genJoin(empty), "");
  rounds++;
}

// deleting the next entry, and the current one, while iterating
for (let round = 0; round < 500; round++) {
  const m = new Map([[1, "x"], [2, "y"], [3, "z"]]);
  let s = "";
  for (const [k, v] of m) { s += k + v; if (k === 1) m.delete(2); }
  check("delete next", s, "1x3z");
  const m2 = new Map([[1, "x"], [2, "y"], [3, "z"]]);
  s = "";
  for (const [k, v] of m2) { s += k + v; m2.delete(k); }
  check("delete current", s + m2.size, "1x2y3z0");
}

// adding entries while iterating (the loop sees them), enough to replace the list
for (let round = 0; round < 200; round++) {
  const m = new Map([[0, 0]]);
  let n = 0;
  for (const [k, v] of m) { n++; if (k < 40) m.set(k + 1, v + 1); }
  check("grow", n, 41);
}

// clear during the loop, then entries added after the clear are visited
for (let round = 0; round < 300; round++) {
  const m = new Map([["a", 1], ["b", 2], ["c", 3]]);
  let s = "";
  for (const [k, v] of m) { s += k; if (k === "a") { m.clear(); m.set("z", 26); } }
  check("clear", s, "az");
}

// an iterator stepped after its end stays done, even when entries are added
for (let round = 0; round < 300; round++) {
  const m = new Map([["k", 1]]);
  const it = m.entries();
  let s = "";
  for (const [k, v] of it) s += k + v;
  m.set("late", 2);
  for (const [k, v] of it) s += k + v;
  check("exhausted", s + it.next().done, "k1true");
}

// array destructuring through replaced intrinsics: %ArrayIteratorPrototype%.next, then Array.prototype[@@iterator]
const arrayIterProto = Object.getPrototypeOf([][Symbol.iterator]());
const origNext = arrayIterProto.next;
let nextCalls = 0;
arrayIterProto.next = function () { nextCalls++; return origNext.call(this); };
for (let round = 0; round < 300; round++) check("wrapped next", pairs(small), "a=1;b=2;");
check("wrapped next calls", nextCalls, 300 * 2 * 2);
arrayIterProto.next = origNext;
const origIter = Array.prototype[Symbol.iterator];
Array.prototype[Symbol.iterator] = function* () { yield "K"; yield "V"; };
for (let round = 0; round < 300; round++) check("replaced array iterator", pairs(small), "K=V;K=V;");
Array.prototype[Symbol.iterator] = origIter;
for (let round = 0; round < 300; round++) check("restored", pairs(small) + genJoin(small), "a=1;b=2;a1b2");

// a Map subclass and a Map with an own @@iterator
class SubMap extends Map {}
const sub = new SubMap([["s", 9]]);
const own = new Map([["o", 1]]);
own[Symbol.iterator] = function* () { yield ["own", 0]; };
for (let round = 0; round < 300; round++) {
  check("submap", pairs(sub), "s=9;");
  check("own iterator", pairs(own), "own=0;");
}

console.log("rounds " + rounds);
console.log(bad === 0 ? "ok" : "bad " + bad);
