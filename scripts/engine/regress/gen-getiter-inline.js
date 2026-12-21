// GetIter on a generator run in line by compiled code (a generator with no own properties under a prototype with
// none, whose prototype is %GeneratorPrototype%, the intrinsic next and @@iterator in place), and every case the
// helper still decides at the same site: an extra prototype between the generator and %GeneratorPrototype%, a
// primitive prototype property, a generator whose prototype was changed, own properties on the prototype, an
// accessor next, a deleted next, and arrays, Maps, Sets, strings and plain iterables through one for-of.
let bad = 0;
function check(name, got, want) {
  if (got !== want) {
    bad++;
    if (bad < 10) console.log("bad " + name + ": got " + String(got) + ", want " + String(want));
  }
}

function join(it) { let s = ""; for (const v of it) s += v; return s; }
// a generator body that loops over another iterable (the site inside compiled generator code)
function* relay(it) { for (const v of it) yield v; }
function relayJoin(it) { return join(relay(it)); }

function* digits(n) { for (let i = 0; i < n; i++) yield i; }
const genProto = Object.getPrototypeOf(digits.prototype);   // %GeneratorPrototype%

let total = 0;
for (let round = 0; round < 3000; round++) {
  check("plain", join(digits(4)), "0123");
  check("relay", relayJoin(digits(3)), "012");
  // other iterables through the same sites
  check("array", join([round % 3, "a"]), (round % 3) + "a");
  check("map", join(new Map([[1, 2]]).keys()), "1");
  check("set", relayJoin(new Set(["s", "t"])), "st");
  check("string", join("xy"), "xy");
  total++;
}

// an extra object between the generator's prototype and %GeneratorPrototype%
function* deep() { yield "d"; }
const middle = Object.create(genProto);
deep.prototype = Object.create(middle);
// a primitive prototype property: the generator's prototype is %GeneratorPrototype% itself
function* prim() { yield "p"; }
prim.prototype = 5;
// own properties on the generator function's prototype (not next or @@iterator)
function* decorated() { yield "o"; }
decorated.prototype.extra = 1;
for (let round = 0; round < 1000; round++) {
  check("deep", join(deep()), "d");
  check("deep proto", Object.getPrototypeOf(Object.getPrototypeOf(deep())), middle);
  check("prim", relayJoin(prim()), "p");
  check("prim proto", Object.getPrototypeOf(prim()), genProto);
  check("decorated", join(decorated()), "o");
}

// next on the middle prototype is the one for-of calls
let middleCalls = 0;
middle.next = function () { middleCalls++; return { value: "m", done: middleCalls % 2 === 0 }; };
for (let round = 0; round < 500; round++) check("middle next", join(deep()), "m");
check("middle next calls", middleCalls, 1000);
delete middle.next;
check("middle next removed", join(deep()), "d");

// a generator whose prototype is changed after it is made
for (let round = 0; round < 500; round++) {
  const g = digits(2);
  let n = 0;
  if (round % 2 === 1)
    Object.setPrototypeOf(g, { next() { return n++ ? { value: undefined, done: true } : { value: "r", done: false }; }, [Symbol.iterator]() { return this; } });
  check("reprototyped " + (round % 2), join(g), round % 2 === 1 ? "r" : "01");
}

// %GeneratorPrototype%.next as an accessor, then restored
const desc = Object.getOwnPropertyDescriptor(genProto, "next");
let getterCalls = 0;
Object.defineProperty(genProto, "next", { get() { getterCalls++; return desc.value; }, configurable: true });
for (let round = 0; round < 300; round++) check("accessor next", join(digits(2)), "01");
check("accessor next read once per loop", getterCalls, 300);
Object.defineProperty(genProto, "next", desc);
check("next restored", join(digits(3)), "012");

// %GeneratorPrototype%.next deleted: for-of finds none and throws
delete genProto.next;
let threw = "no";
try { join(digits(1)); } catch (e) { threw = e.constructor.name; }
check("deleted next throws", threw, "TypeError");
Object.defineProperty(genProto, "next", desc);
for (let round = 0; round < 300; round++) check("restored again", relayJoin(digits(2)), "01");

// non-iterables at the site
for (const v of [1, undefined, {}]) {
  let t = "no";
  try { join(v); } catch (e) { t = e.constructor.name; }
  check("not iterable " + String(v), t, "TypeError");
}

console.log("total " + total);
console.log(bad === 0 ? "ok" : "bad " + bad);
