// for-of over plain objects whose @@iterator is a generator method, run hot: this is the object, the generator's
// prototype is the method's prototype property, super in the method, a getter for @@iterator runs once per loop, a
// method with a default parameter, a plain function returning its own iterator, a non-callable or non-object
// result throws TypeError, an inherited @@iterator, a next on the method's own prototype (taken by for-of), and
// Generator.prototype.next replaced now and then.
let bad = 0;
function check(label, got, want) {
  if (got !== want) { bad++; if (bad < 10) console.log("bad " + label + " got " + String(got) + " want " + String(want)); }
}
function wrap(data) { return { data, *[Symbol.iterator]() { for (const d of this.data) yield d * 2; } }; }
const base = { *items() { yield "s1"; yield "s2"; } };
const withSuper = { __proto__: base, *[Symbol.iterator]() { yield* super.items(); yield "own"; } };
let getterRuns = 0;
const viaGetter = { get [Symbol.iterator]() { getterRuns++; return function* () { yield 1; yield 2; }; } };
const withDefault = { *[Symbol.iterator](n = 3) { for (let i = 0; i < n; i++) yield i; } };
const custom = { [Symbol.iterator]() { let i = 0; return { next: () => ({ value: i, done: i++ >= 2 }) }; } };
const notCallable = { [Symbol.iterator]: 5 };
const notObject = { [Symbol.iterator]() { return 1; } };
const inherited = Object.create({ *[Symbol.iterator]() { yield "inh"; } });
let markedCalls = 0;
const marked = { *[Symbol.iterator]() { yield 1; } };
marked[Symbol.iterator].prototype.next = function () { return { value: "m", done: markedCalls++ % 2 === 1 }; };
function collect(it) { const out = []; for (const v of it) out.push(v); return out.join(","); }
const genProto = Object.getPrototypeOf(function* () {}).prototype;
const origNext = genProto.next;
for (let round = 0; round < 4000; round++) {
  check("this", collect(wrap([round, 1])), (round * 2) + ",2");
  const w = wrap([1]); const it = w[Symbol.iterator]();
  check("prototype", Object.getPrototypeOf(it), w[Symbol.iterator].prototype);
  check("super", collect(withSuper), "s1,s2,own");
  const g0 = getterRuns; check("getter", collect(viaGetter), "1,2"); check("getter once", getterRuns, g0 + 1);
  check("default", collect(withDefault), "0,1,2");
  check("custom", collect(custom), "0,1");
  let e1 = ""; try { collect(notCallable); } catch (e) { e1 = e.constructor.name; } check("not callable", e1, "TypeError");
  let e2 = ""; try { collect(notObject); } catch (e) { e2 = e.constructor.name; } check("not object", e2, "TypeError");
  check("inherited", collect(inherited), "inh");
  check("method prototype in for-of", collect(marked), "m");
  let broke = 0; for (const v of wrap([1, 2, 3])) { if (v === 4) break; broke++; } check("break", broke, 1);
  if (round % 1000 === 999) {
    genProto.next = function () { const r = origNext.call(this); if (!r.done) r.value = "p" + r.value; return r; };
    check("patched next", collect(wrap([5])), "p10");
    genProto.next = origNext;
  }
  check("restored next", collect(wrap([5])), "10");
}
genProto.next = origNext;
console.log(bad === 0 ? "ok" : "bad " + bad);
