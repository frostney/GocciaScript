// for (… of map) gets a Map's entries iterator in compiled code (the iterator object bumped from the nursery), and
// every case the helper still takes: Map.prototype[@@iterator] replaced, made an accessor and restored,
// %MapIteratorPrototype%.next replaced, a map with its own properties, a subclass, a map with another prototype,
// Sets, arrays, strings and generators at the same site, and the entry list growing, compacting and clearing
// under an iterator the compiled code made, with collections while iterators are suspended.
let bad = 0;
function check(name, got, want) {
  if (got !== want) {
    bad++;
    if (bad < 10) console.log("bad " + name + ": got " + String(got) + ", want " + String(want));
  }
}

function join(xs) { let s = ""; for (const x of xs) s += String(x) + ";"; return s; }
function pairs(m) { let s = ""; for (const [k, v] of m) s += k + "=" + v + ";"; return s; }
function firstOf(m) { const [a] = m; return a; }

const small = new Map([["a", 1], ["b", 2]]);
const empty = new Map();
const set = new Set([1, 2]);
function* gen() { yield "g"; }
for (let round = 0; round < 2000; round++) {
  check("small", pairs(small), "a=1;b=2;");
  check("empty", pairs(empty), "");
  check("join map", join(small), "a,1;b,2;");
  check("join set", join(set), "1;2;");
  check("join array", join([3, 4]), "3;4;");
  check("join string", join("xy"), "x;y;");
  check("join gen", join(gen()), "g;");
  check("destructure", String(firstOf(small)), "a,1");
}

// Map.prototype.entries replaced: for-of still takes @@iterator, the original
const origEntries = Map.prototype.entries;
Map.prototype.entries = function* () { yield ["E", 0]; };
for (let round = 0; round < 300; round++) check("entries replaced", pairs(small), "a=1;b=2;");
Map.prototype.entries = origEntries;

// Map.prototype[@@iterator] replaced, then restored
const origIter = Map.prototype[Symbol.iterator];
Map.prototype[Symbol.iterator] = function* () { yield ["R", 9]; };
for (let round = 0; round < 300; round++) check("iterator replaced", pairs(small), "R=9;");
Map.prototype[Symbol.iterator] = origIter;
for (let round = 0; round < 300; round++) check("iterator restored", pairs(small), "a=1;b=2;");

// an accessor whose getter returns the original, then a data property again
let getterCalls = 0;
Object.defineProperty(Map.prototype, Symbol.iterator, {
  get() { getterCalls++; return origIter; }, configurable: true,
});
for (let round = 0; round < 300; round++) check("accessor", pairs(small), "a=1;b=2;");
check("accessor calls", getterCalls, 300);
Object.defineProperty(Map.prototype, Symbol.iterator, { value: origIter, writable: true, configurable: true });
for (let round = 0; round < 300; round++) check("accessor removed", pairs(small), "a=1;b=2;");
check("accessor calls after", getterCalls, 300);

// %MapIteratorPrototype%.next wrapped, then restored
const mapIterProto = Object.getPrototypeOf(new Map()[Symbol.iterator]());
const origNext = mapIterProto.next;
let nextCalls = 0;
mapIterProto.next = function () { nextCalls++; return origNext.call(this); };
for (let round = 0; round < 300; round++) check("wrapped next", pairs(small), "a=1;b=2;");
check("wrapped next calls", nextCalls, 300 * 3);
mapIterProto.next = origNext;
for (let round = 0; round < 300; round++) check("next restored", pairs(small), "a=1;b=2;");

// own properties: a plain one, then an own @@iterator
const own = new Map([["o", 1]]);
own.extra = true;
const ownIter = new Map([["o", 1]]);
ownIter[Symbol.iterator] = function* () { yield ["own", 2]; };
for (let round = 0; round < 300; round++) {
  check("own property", pairs(own), "o=1;");
  check("own iterator", pairs(ownIter), "own=2;");
}

// a subclass, one overriding @@iterator, and a map whose prototype changed
class Sub extends Map {}
class SubIter extends Map { *[Symbol.iterator]() { yield ["sub", 3]; } }
const moved = new Map([["m", 4]]);
Object.setPrototypeOf(moved, { *[Symbol.iterator]() { yield ["proto", 5]; } });
for (let round = 0; round < 300; round++) {
  check("subclass", pairs(new Sub([["s", 1]])), "s=1;");
  check("subclass iterator", pairs(new SubIter([["s", 1]])), "sub=3;");
  check("other prototype", pairs(moved), "proto=5;");
}

// the entry list grows under the iterator (the list replaced), is compacted while iterated, and is cleared
for (let round = 0; round < 100; round++) {
  const m = new Map([[0, 0]]);
  let n = 0;
  for (const [k] of m) { n++; if (k < 100) m.set(k + 1, k); }
  check("grow", n, 101);
}
for (let round = 0; round < 50; round++) {
  const m = new Map();
  for (let i = 0; i < 200; i++) m.set(i, i);
  let sum = 0;
  let seen = 0;
  for (const [k, v] of m) {
    seen++;
    sum += v;
    if (k === 10) for (let i = 11; i < 190; i++) m.delete(i);
    if (k === 195) m.set(500, 500);
  }
  // 0..10, 190..199 and 500
  check("compact", seen + ":" + sum, "22:" + (55 + 1945 + 500));
}
for (let round = 0; round < 200; round++) {
  const m = new Map([["a", 1], ["b", 2], ["c", 3]]);
  let s = "";
  for (const [k] of m) { s += k; if (k === "a") { m.clear(); m.set("z", 26); } }
  check("clear", s, "az");
}

// generators suspended part-way through a map while collections run, and resumed. --gc-verify walks the whole old
// space at every collection, so that space is kept small: only the junk's last 8 objects survive a collection, and
// each round asks for a major one, which frees the junk promoted so far and marks the suspended generators
function* walk(m) { for (const [k, v] of m) yield k + v; }
for (let round = 0; round < 40; round++) {
  const maps = [];
  for (let i = 0; i < 50; i++) maps.push(new Map([["x" + i, i], ["y", 1]]));
  const gens = maps.map(walk);
  let s = "";
  for (const g of gens) s += g.next().value;
  const junk = [];
  for (let i = 0; i < 20000; i++) junk[i % 8] = { i, s: "j" + i };
  if (typeof GocciaHost !== "undefined") GocciaHost.gc();
  for (const g of gens) s += g.next().value + g.next().done;
  let want = "";
  for (let i = 0; i < 50; i++) want += "x" + i + i;
  for (let i = 0; i < 50; i++) want += "y1true";
  check("suspended", s, want);
}

// a map iterated while building many others (nursery full part-way)
for (let round = 0; round < 20; round++) {
  const outer = new Map();
  for (let i = 0; i < 300; i++) outer.set(i, new Map([[i, i * 2]]));
  let total = 0;
  for (const [, inner] of outer) for (const [, v] of inner) total += v;
  check("nested", total, 300 * 299);
}

// a loop where only the Map iterators allocate: with a small nursery (GOCCIA_NURSERY_KB=16 or 64) a bump that
// passed the nursery's limit would write past it
const noEntries = new Map();
const oneEntry = new Map([[1, 1]]);
let steps = 0;
for (let round = 0; round < 20000; round++) {
  for (const x of noEntries) steps += 1000;
  for (const [k] of oneEntry) steps += k;
}
check("only iterators allocate", steps, 20000);

console.log(bad === 0 ? "ok" : "bad " + bad);
