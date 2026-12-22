// the optimizing tier stores a run of adds to an object it just allocated with only the last add's shape (nothing
// between them can leave the region or look at the shape), keeps the object in a register from one store to the
// next, and stores a constant value straight. Each case here makes one of those wrong if it reaches too far: a
// field initializer's guarded read between two fields that leaves the region part way, an add after a literal's
// own properties whose epoch check leaves the region, adds to two objects interleaved (one in the shape the other
// just reached), a field initializer whose call looks at the object's keys, a constant stored after a join whose
// arms leave different values in the register, and constants of every kind.
// Every result is checked against a reference computed without the function under test
let bad = 0;
function check(what, got, want) { if (!Object.is(got, want)) { bad++; if (bad < 20) console.log('FAIL', what, got, want); } }

// a field initializer reads a global's property between two fields; the global's shape changes part way, so that
// read leaves the region with the first field stored
const G = { v: 5 };
class Fg { a = 1; b = G.v + 1; c = 3; }
function guarded(n) { let s = 0; for (let i = 0; i < n; i++) { const o = new Fg(); s += o.a + o.b + o.c + Object.keys(o).length; } return s; }
for (let r = 0; r < 40; r++) {
  if (r === 20) G.w = 1;
  if (r === 30) G.v = 15;
  check('guarded ' + r, guarded(3000), 3000 * (1 + (r < 30 ? 6 : 16) + 3 + 3));
}

// a literal's properties, then an add whose epoch check leaves the region once a prototype changed
function lit(n) { let s = 0; for (let i = 0; i < n; i++) { const o = { a: i, k: 1 }; o.b = i; s += o.a + o.k + o.b; } return s; }
for (let r = 0; r < 40; r++) {
  if (r === 20 || r === 30) Object.defineProperty(Object.prototype, 'zzAddRun' + r, { get() { return 0; }, configurable: true });
  check('literal ' + r, lit(3000), 3000 * 2999 + 3000);
}
delete Object.prototype.zzAddRun20;
delete Object.prototype.zzAddRun30;

// adds to two young objects interleaved, one reaching the shape the other has before the other's next add
function pair2(n) {
  let s = 0;
  for (let i = 0; i < n; i++) {
    const p = {}; const q = {};
    q.a = i; p.a = 2 * i; q.b = 5;
    s += p.a + q.a + q.b + Object.keys(p).length * 10 + Object.keys(q).length * 100;
  }
  return s;
}
for (let r = 0; r < 30; r++) check('pair2 ' + r, pair2(3000), 3000 * 2999 / 2 * 3 + 3000 * (5 + 10 + 200));

// adds to two young objects interleaved
function pair(n) {
  let s = 0;
  for (let i = 0; i < n; i++) {
    const p = {}; const q = {};
    p.a = i; q.a = 2 * i; p.b = 3; q.b = 4; p.c = null; q.c = true;
    s += p.a + q.a + p.b + q.b + (p.c === null ? 1 : 100) + (q.c === true ? 1 : 100) + Object.keys(p).length + Object.keys(q).length;
  }
  return s;
}
for (let r = 0; r < 30; r++) check('pair ' + r, pair(3000), 3000 * 2999 / 2 * 3 + 3000 * (7 + 2 + 6));

// a field initializer's call looks at the keys defined so far
class Fk { a = 1; b = 2; n = Object.keys(this).length; c = 3; m = Object.keys(this).join(''); }
function keyed(n) { let s = 0, t = ''; for (let i = 0; i < n; i++) { const o = new Fk(); s += o.a + o.b + o.n + o.c; t = o.m; } return s + t.length * 1000000 + (t === 'abnc' ? 0 : 1e9); }
for (let r = 0; r < 30; r++) check('keyed ' + r, keyed(3000), 3000 * 8 + 4000000);

// a constant stored after a join: one arm ends with a store into the young object, the other with a store into
// another object (no phi, so no moves between the arms' last stores and the join)
function joined(n, other) {
  let s = 0;
  for (let i = 0; i < n; i++) {
    const o = {}; o.a = 1;
    if (i & 1) { o.b = 2; } else { o.b = 3; other.z = i; }
    o.c = 7;
    s += o.a + o.b + o.c + Object.keys(o).length;
  }
  return s;
}
function joinedB(n, other) {
  let s = 0;
  for (let i = 0; i < n; i++) {
    const o = {}; o.a = 1;
    if (i & 1) { o.b = 3; other.z = i; } else { o.b = 2; }
    o.c = 7;
    s += o.a + o.b + o.c + Object.keys(o).length;
  }
  return s;
}
const other = { y: 0, z: 5 };
for (let r = 0; r < 30; r++) {
  const want = 3000 * (1 + 7 + 3) + 1500 * 2 + 1500 * 3;
  check('join A ' + r, joined(3000, other), want);
  check('join B ' + r, joinedB(3000, other), want);
  check('join other ' + r, Object.keys(other).join(), 'y,z');
}

// constants of every kind, as class fields and as adds
class Kc { i = 7; n = -3; z = 0; t = true; f = false; u = undefined; l = null; s = 'str'; d = 1.5; }
function kinds(n) {
  let s = 0;
  for (let i = 0; i < n; i++) {
    const o = new Kc();
    const p = {}; p.i = 7; p.t = true; p.f = false; p.u = undefined; p.l = null; p.s = 'str'; p.d = 1.5;
    s += o.i + o.n + o.z + (o.t ? 1 : 0) + (o.f ? 100 : 0) + (o.u === undefined ? 1 : 100) + (o.l === null ? 1 : 100) +
      o.s.length + o.d;
    s += p.i + (p.t ? 1 : 0) + (p.f ? 100 : 0) + (p.u === undefined ? 1 : 100) + (p.l === null ? 1 : 100) + p.s.length + p.d;
  }
  return s;
}
for (let r = 0; r < 30; r++) check('kinds ' + r, kinds(2000), 2000 * (7 - 3 + 0 + 1 + 0 + 1 + 1 + 3 + 1.5 + 7 + 1 + 0 + 1 + 1 + 3 + 1.5));

console.log(bad === 0 ? 'ok' : 'FAILED ' + bad);
if (bad) throw new Error('opt-add-run: ' + bad + ' failures');
