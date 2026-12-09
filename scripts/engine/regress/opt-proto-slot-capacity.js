// optimized regions read a property's slot without checking the object's inline capacity when it is known to hold
// the slot: a prototype holder (the object its checked shapes lead to: its capacity read when the region compiles,
// as an object's never changes), and an object the region allocated. A slot past the inline capacity is read from
// the overflow store: a prototype with more methods than it holds inline, objects grown past theirs
let bad = 0;
function check(what, got, want) { if (!Object.is(got, want)) { bad++; console.log('FAIL', what, got, want); } }

// a constructor's prototype with many methods: the later ones past its inline slots
function Many(v) { this.v = v; }
Many.prototype.m0 = function () { return this.v + 0; };
Many.prototype.m1 = function () { return this.v + 1; };
Many.prototype.m2 = function () { return this.v + 2; };
Many.prototype.m3 = function () { return this.v + 3; };
Many.prototype.m4 = function () { return this.v + 4; };
Many.prototype.m5 = function () { return this.v + 5; };
Many.prototype.m6 = function () { return this.v + 6; };
Many.prototype.m7 = function () { return this.v + 7; };
Many.prototype.m8 = function () { return this.v + 8; };
Many.prototype.m9 = function () { return this.v + 9; };
Many.prototype.k3 = 300;
Many.prototype.k9 = 900;
function callAll(os, n) {
  let s = 0;
  for (let i = 0; i < n; i++) {
    const o = os[i & 3];
    s += o.m0() + o.m3() + o.m4() + o.m5() + o.m9() + o.k3 + o.k9;
  }
  return s;
}
{
  const os = [new Many(1), new Many(2), new Many(3), new Many(4)];
  let w = 0;
  for (let i = 0; i < 200; i++) { const v = (i & 3) + 1; w += 5 * v + 21 + 1200; }
  let ok = true;
  for (let r = 0; r < 300; r++) if (callAll(os, 200) !== w) { ok = false; check('many round ' + r, callAll(os, 200), w); break; }
  check('many', ok, true);
}

// two levels up: a class's methods past a base class prototype's inline slots
class Base {
  constructor(v) { this.v = v; }
  a0() { return this.v * 2; }
  a1() { return 1; }
  a2() { return 2; }
  a3() { return 3; }
  a4() { return 4; }
  a5() { return 5; }
  a6() { return this.v * 3; }
}
class Derived extends Base {
  d0() { return this.a0() + this.a6(); }
}
function deep(os, n) { let s = 0; for (let i = 0; i < n; i++) s += os[i & 1].d0() + os[i & 1].a5(); return s; }
{
  const os = [new Derived(1), new Derived(2)];
  let ok = true;
  for (let r = 0; r < 300; r++) if (deep(os, 100) !== 50 * 10 + 50 * 15) { ok = false; check('deep round ' + r, deep(os, 100), 1250); break; }
  check('deep', ok, true);
}

// a prototype in dictionary mode (a property deleted) with its methods past its inline slots
function Dict(v) { this.v = v; }
Dict.prototype.x0 = 0;
Dict.prototype.x1 = 1;
Dict.prototype.x2 = 2;
Dict.prototype.x3 = 3;
Dict.prototype.x4 = 4;
Dict.prototype.x5 = 5;
Dict.prototype.get = function () { return this.v + this.x5; };
delete Dict.prototype.x0;
function dict(os, n) { let s = 0; for (let i = 0; i < n; i++) s += os[i & 1].get() + os[i & 1].x4; return s; }
{
  const os = [new Dict(1), new Dict(2)];
  let ok = true;
  for (let r = 0; r < 300; r++) if (dict(os, 100) !== 50 * 10 + 50 * 11) { ok = false; check('dict round ' + r, dict(os, 100), 1010); break; }
  check('dict', ok, true);
}

// own properties past an object's inline slots, read with one shape at the site: objects made before their
// constructor learned how many properties it adds (four inline), literal objects grown, and objects the region
// allocates
function Grow(v) { this.a = v; this.b = v + 1; this.c = v + 2; this.d = v + 3; this.e = v + 4; this.f = v + 5; }
function own(os, n) {
  let s = 0;
  for (let i = 0; i < n; i++) { const o = os[i % os.length]; s += o.a + o.d + o.e + o.f; }
  return s;
}
function ownLit(os, n) {
  let s = 0;
  for (let i = 0; i < n; i++) { const o = os[i % os.length]; s += o.p + o.s + o.t + o.u; }
  return s;
}
function fresh(n) {
  let s = 0;
  for (let i = 0; i < n; i++) { const o = new Grow(i); s += o.a + o.c + o.f; }
  return s;
}
{
  const os = [new Grow(10)];
  for (let i = 0; i < 20; i++) os.push(new Grow(i));
  let w = 0;
  for (let i = 0; i < 100; i++) { const o = os[i % os.length]; w += o.a + o.d + o.e + o.f; }
  let ok = true;
  for (let r = 0; r < 300; r++) if (own(os, 100) !== w) { ok = false; check('own round ' + r, own(os, 100), w); break; }
  check('own', ok, true);
  const lits = [];
  for (let i = 0; i < 4; i++) { const o = { p: i }; o.q = 1; o.r = 2; o.s = 3; o.t = 4; o.u = i * 5; lits.push(o); }
  let wl = 0;
  for (let i = 0; i < 100; i++) { const o = lits[i % 4]; wl += o.p + o.s + o.t + o.u; }
  let okl = true;
  for (let r = 0; r < 300; r++) if (ownLit(lits, 100) !== wl) { okl = false; check('lit round ' + r, ownLit(lits, 100), wl); break; }
  check('lit', okl, true);
  let wf = 0;
  for (let i = 0; i < 100; i++) wf += 3 * i + 7;
  let okf = true;
  for (let r = 0; r < 300; r++) if (fresh(100) !== wf) { okf = false; check('fresh round ' + r, fresh(100), wf); break; }
  check('fresh', okf, true);
}

console.log(bad === 0 ? 'ok' : 'FAILED ' + bad);
