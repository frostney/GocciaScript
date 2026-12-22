// the optimizing tier inlines a `new` of one class's constructor behind a guard that compares the callee with that
// closure and checks its shape only: a class's prototype is read-only and not configurable, and its field
// initializer sits in an internal read-only slot, so that closure with that shape has both still. Each case here
// changes what the site constructs part way: the binding rebound to another class, another class of the same
// code (other captured values), a plain function whose writable prototype is replaced, static members added and
// deleted (other slots for the field initializer), and a constructor with many statics (the initializer in an
// overflow slot).
// Every result is checked against a reference computed without the function under test
let bad = 0;
function check(what, got, want) { if (!Object.is(got, want)) { bad++; if (bad < 20) console.log('FAIL', what, got, want); } }

// the binding rebound to another class part way through the runs
let P = class { f = 3; constructor(a) { this.a = a; } sum() { return this.a + this.f; } };
const P2 = class { f = 7; constructor(a) { this.a = a * 2; } sum() { return this.a + this.f; } };
function rebound(n) { let s = 0; for (let i = 0; i < n; i++) s += new P(i).sum(); return s; }
for (let r = 0; r < 40; r++) {
  if (r === 24) P = P2;
  const want = r < 24 ? 3000 * 2999 / 2 + 3000 * 3 : 3000 * 2999 + 3000 * 7;
  check('rebound ' + r, rebound(3000), want);
}

// other classes of the same code: the site saw the first one while it compiled
function makeClass(k) { return class { v = k; constructor(a) { this.a = a; } }; }
const K1 = makeClass(1), K2 = makeClass(100);
function sameCode(C, n) { let s = 0; for (let i = 0; i < n; i++) { const o = new C(i); s += o.a + o.v; } return s; }
for (let r = 0; r < 40; r++) {
  const k = r < 20 || (r & 1) ? 1 : 100;
  check('same code ' + r, sameCode(k === 1 ? K1 : K2, 3000), 3000 * 2999 / 2 + 3000 * k);
}

// a plain function: its prototype is writable, replaced part way (the site's guard still checks it)
function F(a) { this.a = a; }
F.prototype.get = function () { return this.a; };
function plain(n) { let s = 0; for (let i = 0; i < n; i++) s += new F(i).get(); return s; }
for (let r = 0; r < 40; r++) {
  if (r === 20) F.prototype = { get() { return -this.a; } };
  if (r === 30) F.prototype = { get() { return 2 * this.a; } };
  const m = r < 20 ? 1 : r < 30 ? -1 : 2;
  check('plain ' + r, plain(3000), m * 3000 * 2999 / 2);
}

// static members added and deleted between runs: the constructor's shape changes, and with a delete the slots
// after the deleted one move
class S {
  static s1() { return 1; }
  static s2() { return 2; }
  g = 5;
  h = this.g * 2;
  constructor(a) { this.a = a; }
}
function statics(n) { let s = 0; for (let i = 0; i < n; i++) { const o = new S(i); s += o.a + o.g + o.h; } return s; }
for (let r = 0; r < 48; r++) {
  if (r === 16) S.extra = 9;
  if (r === 24) delete S.s1;
  if (r === 32) { delete S.extra; S.s3 = function () { return 3; }; }
  check('statics ' + r, statics(3000), 3000 * 2999 / 2 + 3000 * 15);
}
check('statics s2', S.s2(), 2);
check('statics s1 gone', typeof S.s1, 'undefined');

// the constructor's name, then its length, deleted: the slots after them move down, its field initializer's among
// them (a static added later sits after it), and the initializer reads a captured variable through its closure
function makeShift(k) { return class { q = k * 3; constructor(a) { this.a = a; } }; }
const Sh = makeShift(4);
Sh.after = 77;
function shifted(n) { let s = 0; for (let i = 0; i < n; i++) { const o = new Sh(i); s += o.a + o.q; } return s; }
for (let r = 0; r < 40; r++) {
  if (r === 20) delete Sh.name;
  if (r === 28) delete Sh.length;
  check('shifted ' + r, shifted(3000), 3000 * 2999 / 2 + 3000 * 12);
}
check('shifted after', Sh.after, 77);

// many statics before the field initializer is used: its slot past the constructor's inline slots
class M {
  static a1 = 1; static a2 = 2; static a3 = 3; static a4 = 4; static a5 = 5; static a6 = 6; static a7 = 7;
  static a8 = 8; static a9 = 9;
  w = 11;
  constructor(a) { this.a = a; }
}
function many(n) { let s = 0; for (let i = 0; i < n; i++) { const o = new M(i); s += o.a + o.w; } return s; }
for (let r = 0; r < 32; r++) {
  if (r === 20) { delete M.a3; M.b1 = 1; }
  check('many ' + r, many(3000), 3000 * 2999 / 2 + 3000 * 11);
}
check('many statics', M.a1 + M.a9 + M.b1, 11);

console.log(bad === 0 ? 'ok' : 'FAILED ' + bad);
if (bad) throw new Error('opt-new-callee-cell: ' + bad + ' failures');
