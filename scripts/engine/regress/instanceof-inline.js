// instanceof run in line by compiled code: a bytecode constructor's cached prototype slot, the left side's
// prototype chain walked a few steps, and every case the helper still decides (a proxy on the chain, a longer
// chain, a changed prototype property, an own Symbol.hasInstance, a bound function, a native constructor,
// a primitive or null-prototype left side).
let bad = 0;
function check(name, got, want) {
  if (got !== want) {
    bad++;
    console.log("bad " + name + ": got " + String(got) + ", want " + String(want));
  }
}

class Base {}
class D1 extends Base {}
class D2 extends D1 {}
class D3 extends D2 {}
class D4 extends D3 {}
class D5 extends D4 {}
class Other {}
function Plain() {}

function isA(x, F) { return x instanceof F; }

const samples = [
  new Base(), new D1(), new D2(), new D3(), new D4(), new D5(), new Other(), new Plain(),
  {}, Object.create(null), [], 1, "s", null, undefined, true, Symbol("x"), 2.5,
];
const ctors = [Base, D1, D2, D3, D4, D5, Other, Plain, Object, Array];
const names = ["Base", "D1", "D2", "D3", "D4", "D5", "Other", "Plain", "Object", "Array"];
// the expected results, decided by walking the chain here
function expect(x, F) {
  if ((typeof x !== "object" && typeof x !== "function") || x === null) return false;
  let p = Object.getPrototypeOf(x);
  while (p !== null) {
    if (p === F.prototype) return true;
    p = Object.getPrototypeOf(p);
  }
  return false;
}

let hits = 0;
for (let round = 0; round < 300; round++) {
  for (let i = 0; i < samples.length; i++) {
    for (let j = 0; j < ctors.length; j++) {
      const got = isA(samples[i], ctors[j]);
      if (got) hits++;
      if (round % 50 === 0) check("sample " + i + " instanceof " + names[j], got, expect(samples[i], ctors[j]));
    }
  }
}

// a proxy as the left side and on its chain: the helper's walk ([[GetPrototypeOf]] runs the trap)
let trapCalls = 0;
const proxied = new Proxy(new D2(), {
  getPrototypeOf(t) { trapCalls++; return Reflect.getPrototypeOf(t); },
});
const behindProxy = Object.create(new Proxy(Object.create(D1.prototype), {}));
for (let round = 0; round < 500; round++) {
  check("proxy left " + round % 7, isA(proxied, D1), true);
  check("proxy on chain", isA(behindProxy, D1), true);
  check("proxy on chain miss", isA(behindProxy, Other), false);
}
check("proxy trap ran", trapCalls >= 500, true);
// a trap that answers another prototype than its target's: only the trap knows the chain
let lies = 0;
const liar = new Proxy(new D2(), { getPrototypeOf(t) { lies++; return Other.prototype; } });
const behindLiar = Object.create(liar);
for (let round = 0; round < 500; round++) {
  check("lying proxy left", isA(liar, Other), true);
  check("lying proxy left miss", isA(liar, D1), false);
  check("lying proxy on chain", isA(behindLiar, Other), true);
}
check("lying trap ran", lies, 1500);

// the left side's prototype changed after the code warmed up
function Swap() {}
const s = new Swap();
for (let round = 0; round < 500; round++) {
  if (round === 250) Object.setPrototypeOf(s, Other.prototype);
  check("swapped " + (round < 250), isA(s, Swap), round < 250);
  check("swapped other " + (round < 250), isA(s, Other), round >= 250);
}

// the constructor's prototype property replaced, then set to a primitive (TypeError)
function Moving() {}
const m1 = new Moving();
for (let round = 0; round < 600; round++) {
  if (round === 200) Moving.prototype = {};
  if (round === 400) Moving.prototype = 7;
  let got;
  try { got = isA(m1, Moving); } catch (e) { got = e.constructor.name; }
  check("moving " + Math.floor(round / 200), got, round < 200 ? true : round < 400 ? false : "TypeError");
}

// an own Symbol.hasInstance added after warmup, and a static one on a class
function Late() {}
const late = new Late();
class Static { static [Symbol.hasInstance](v) { return v === 42; } }
for (let round = 0; round < 500; round++) {
  if (round === 250) Object.defineProperty(Late, Symbol.hasInstance, { value: () => false });
  check("late hasInstance " + (round < 250), isA(late, Late), round < 250);
  check("static hasInstance 42", isA(42, Static), true);
  check("static hasInstance obj", isA(new Static(), Static), false);
}

// bound functions, natives and a non-callable right side
const BoundD1 = D1.bind(null);
for (let round = 0; round < 400; round++) {
  check("bound", isA(new D3(), BoundD1), true);
  check("bound miss", isA(new Base(), BoundD1), false);
  check("native Map", isA(new Map(), Map), true);
  check("native Array", isA([], Array), true);
  check("native Object", isA(Object.create(null), Object), false);
  let threw = "no";
  try { isA({}, {}); } catch (e) { threw = e.constructor.name; }
  check("non-callable right", threw, "TypeError");
}

// many shapes of left side through one site (the chain longer than the code walks)
const deep = [];
let proto = D5.prototype;
for (let d = 0; d < 12; d++) {
  proto = Object.create(proto);
  deep.push(Object.create(proto));
}
for (let round = 0; round < 300; round++) {
  for (let d = 0; d < deep.length; d++) {
    check("deep base " + d, isA(deep[d], Base), true);
    check("deep other " + d, isA(deep[d], Other), false);
  }
}

// a function the right side's own prototype chain names (Function.prototype's [Symbol.hasInstance])
for (let round = 0; round < 300; round++) {
  check("function instanceof Function", isA(isA, Function), true);
  check("class instanceof Object", isA(D1, Object), true);
}

console.log("hits " + hits);
console.log(bad === 0 ? "ok" : "bad " + bad);
