// A collection marks each frame whose dead registers it cleared, and the next one stops at the first marked frame from
// the top (Goccia.GCLive.inc GCClearDead): the push of another frame in its place takes the mark away. Each loop below
// drops a value and then pushes a frame in one of the engine's ways, where the turn before it left a marked one, and
// has the callee collect. A push that kept the mark would hide the loop's own frame from the collection, whose heap
// verification then stops the run ("cleared frame"). So this says something only under --gc-verify and a nursery of
// 16 KiB (GOCCIA_NURSERY_KB=16), as the stress sweep runs it; engine.yml runs it so in each tier.
// The turns reach past the optimizing tier's threshold (OPT_HOT, 1,000 calls). Prints ok.
const TURNS = 1500;
const table = [{ n: 1 }, { n: 2 }];
let bad = 0;
const check = (what, got, want) => { if (got !== want) { bad++; console.log("FAILED", what, got, want); } };
// allocates more than a nursery of 16 KiB at every 211th call, so that each way below meets collections in the callee.
// (A prime: the calls of a turn take turns at it.) Answers 1
let calls = 0;
const fill = () => {
  let last = null;
  for (let k = calls++ % 211 === 0 ? 300 : 1; k > 0; k--) last = [k, k, k, k];
  return last[0];
};

const one = (i) => fill();
const rest = (...values) => fill() + values.length - 2;
function counted(i) { return fill() + arguments.length - 1; }
const holder = {
  method(i) { return fill(); },
  get size() { return fill(); },
  set size(value) { fill(); },
  valueOf() { return fill(); },
};
class Base { constructor(i) { this.n = fill(); } }
class Derived extends Base { constructor(i) { super(i); this.m = fill(); } }
class Implicit extends Base { }
class Field { n = fill(); }
class DerivedField extends Base { m = fill(); }
function* steps(i) { yield fill(); yield fill(); return fill(); }
const outer = { *steps(i) { yield* steps(i); } };
const proxy = new Proxy(table, { get: (target, key) => fill() });
const bound = one.bind(null, 0);

const ways = {
  call: () => { let s = 0; for (let i = 0; i < TURNS; i++) { const kept = table[i & 1]; s += kept.n; s += one(i); } return s; },
  method: () => { let s = 0; for (let i = 0; i < TURNS; i++) { const kept = table[i & 1]; s += kept.n; s += holder.method(i); } return s; },
  rest: () => { let s = 0; for (let i = 0; i < TURNS; i++) { const kept = table[i & 1]; s += kept.n; s += rest(i, i); } return s; },
  args: () => { let s = 0; for (let i = 0; i < TURNS; i++) { const kept = table[i & 1]; s += kept.n; s += counted(i); } return s; },
  spread: () => { let s = 0; for (let i = 0; i < TURNS; i++) { const kept = table[i & 1]; s += kept.n; s += one(...[i]); } return s; },
  call3: () => { let s = 0; for (let i = 0; i < TURNS; i++) { const kept = table[i & 1]; s += kept.n; s += one.call(null, i); } return s; },
  bound: () => { let s = 0; for (let i = 0; i < TURNS; i++) { const kept = table[i & 1]; s += kept.n; s += bound(); } return s; },
  callback: () => { let s = 0; for (let i = 0; i < TURNS; i++) { const kept = table[i & 1]; s += kept.n; s += [i].map(one)[0]; } return s; },
  getter: () => { let s = 0; for (let i = 0; i < TURNS; i++) { const kept = table[i & 1]; s += kept.n; s += holder.size; } return s; },
  setter: () => { let s = 0; for (let i = 0; i < TURNS; i++) { const kept = table[i & 1]; s += kept.n; holder.size = i; s++; } return s; },
  coercion: () => { let s = 0; for (let i = 0; i < TURNS; i++) { const kept = table[i & 1]; s += kept.n; s += +holder; } return s; },
  trap: () => { let s = 0; for (let i = 0; i < TURNS; i++) { const kept = table[i & 1]; s += kept.n; s += proxy.n; } return s; },
  construct: () => { let s = 0; for (let i = 0; i < TURNS; i++) { const kept = table[i & 1]; s += kept.n; s += new Base(i).n; } return s; },
  derived: () => { let s = 0; for (let i = 0; i < TURNS; i++) { const kept = table[i & 1]; s += kept.n; s += new Derived(i).m; } return s; },
  implicit: () => { let s = 0; for (let i = 0; i < TURNS; i++) { const kept = table[i & 1]; s += kept.n; s += new Implicit(i).n; } return s; },
  field: () => { let s = 0; for (let i = 0; i < TURNS; i++) { const kept = table[i & 1]; s += kept.n; s += new Field().n; } return s; },
  derivedField: () => { let s = 0; for (let i = 0; i < TURNS; i++) { const kept = table[i & 1]; s += kept.n; s += new DerivedField(i).m; } return s; },
  tail: () => {
    const down = (depth, i) => (depth === 0 ? fill() : down(depth - 1, i));
    let s = 0;
    for (let i = 0; i < TURNS; i++) { const kept = table[i & 1]; s += kept.n; s += down(3, i); }
    return s;
  },
  thrown: () => {
    const fail = (i) => { fill(); throw table; };
    let s = 0;
    for (let i = 0; i < TURNS; i++) {
      const kept = table[i & 1];
      s += kept.n;
      try { fail(i); } catch (error) { s += one(i); }
    }
    return s;
  },
};
// the values a turn adds: 1 or 2 of the table, and what the callee answers, always 1
const want = TURNS / 2 * 3 + TURNS;
for (const name of Object.keys(ways)) for (let r = 0; r < 2; r++) check(name, ways[name](), want);

const generators = {
  forOf: () => { let s = 0; for (let i = 0; i < TURNS; i++) { const kept = table[i & 1]; s += kept.n; for (const step of steps(i)) s += step; } return s; },
  next: () => {
    let s = 0;
    for (let i = 0; i < TURNS; i++) {
      const kept = table[i & 1];
      s += kept.n;
      const made = steps(i);
      s += made.next().value;
      const again = table[i & 1];
      s += again.n * 0 + made.next().value;
    }
    return s;
  },
  star: () => { let s = 0; for (let i = 0; i < TURNS; i++) { const kept = table[i & 1]; s += kept.n; for (const step of outer.steps(i)) s += step; } return s; },
  spread: () => { let s = 0; for (let i = 0; i < TURNS; i++) { const kept = table[i & 1]; s += kept.n; s += [...steps(i)].length; } return s; },
  long: () => {
    // one generator resumed on every turn
    const all = (function* () { for (let i = 0; i < TURNS; i++) yield fill() + 1; })();
    let s = 0;
    for (const step of all) { const kept = table[s & 1]; s += kept.n * 0 + step; s += 0; }
    return s + TURNS / 2 * 3;
  },
};
for (const name of Object.keys(generators)) for (let r = 0; r < 2; r++) check("generator " + name, generators[name](), want + TURNS);

// a callee the optimizing tier inlined, whose guard fails on an object of another shape: its frame is pushed then, and
// that call collects, as the one before it did, which left its frame marked (GOCCIA_OPTLOG=1 shows the deopt)
const shapes = [{ v: 1 }, { w: 0, v: 1 }];
const read = (o) => { const v = o.v; return v * fill(); };
const inlined = (from) => {
  let s = 0;
  for (let i = 0; i < TURNS; i++) {
    const kept = table[i & 1];
    s += kept.n;
    if (i === from - 1 || i === from) calls = 0;
    s += read(shapes[i >= from ? 1 : 0]);
  }
  return s;
};
for (let r = 0; r < 4; r++) check("inlined", inlined(TURNS), want);
for (let r = 0; r < 4; r++) check("inlined, another shape", inlined(TURNS - 8), want);

const later = async (i) => { const kept = table[i & 1]; const n = kept.n; await null; const again = table[i & 1]; return n + again.n * 0 + one(i); };
const waits = async () => { let s = 0; for (let i = 0; i < TURNS; i++) { const kept = table[i & 1]; s += kept.n * 0; s += await later(i); } return s; };
waits().then((s) => {
  check("async", s, want);
  console.log(bad === 0 ? "ok" : "FAILED " + bad);
  if (bad) throw new Error("cleared-frame-marks: " + bad + " failures");
});
