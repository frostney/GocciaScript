// optimized regions check a property receiver that no instruction of the region writes once at their entry (its
// shape, kind and inline capacity), and the prototype holders of one-shape gets in loops that change no shape; the
// loop's accesses then skip those checks. A later entry with another object, an object of the same shape with a
// smaller inline capacity, or a prototype changed between entries must fail the entry's check, and after a loop
// iteration or a branch that runs code which can change a shape, what was known holds only once checked again
let bad = 0;
function check(what, got, want) { if (!Object.is(got, want)) { bad++; console.log('FAIL', what, got, want); } }

// another shape at a later entry: the same properties in the other order
function sumAB(o, n) { let s = 0; for (let i = 0; i < n; i++) s += o.a * 3 + o.b; return s; }
{
  const os = [{ a: 1, b: 2 }, { a: 2, b: 3 }];
  let ok = true;
  for (let r = 0; r < 300; r++) {
    const o = os[r & 1];
    if (sumAB(o, 100) !== 100 * (o.a * 3 + o.b)) { ok = false; check('ab round ' + r, sumAB(o, 100), 100 * (o.a * 3 + o.b)); break; }
  }
  check('ab', ok, true);
  check('ba', sumAB({ b: 5, a: 7 }, 100), 2600);
  check('ab again', sumAB(os[0], 100), 500);
  check('ba again', sumAB({ b: 1, a: 4 }, 100), 1300);
}

// the same shape with fewer inline slots: a literal grown one property at a time, and the first object a constructor
// makes (four inline, later ones as many as it learned it adds); the values objects, which no check after the read
// would catch
const TAG = { tag: 1 };
function countTU(o, n) { let c = 0; for (let i = 0; i < n; i++) { if (o.u === TAG) c++; if (o.t === TAG) c += 2; } return c; }
{
  const full = [];
  for (let i = 0; i < 4; i++) full.push({ p: i, q: 1, r: 2, s: 3, t: TAG, u: TAG });
  let ok = true;
  for (let r = 0; r < 300; r++) if (countTU(full[r & 3], 100) !== 300) { ok = false; check('full round ' + r, countTU(full[r & 3], 100), 300); break; }
  check('full', ok, true);
  const grown = { p: 9 };
  grown.q = 1; grown.r = 2; grown.s = 3; grown.t = TAG; grown.u = TAG;
  check('grown', countTU(grown, 100), 300);
  check('full again', countTU(full[1], 100), 300);
  check('grown again', countTU(grown, 100), 300);
}
function Grow(v) { this.p0 = v; this.p1 = v + 1; this.p2 = v + 2; this.p3 = v + 3; this.p4 = TAG; this.p5 = TAG; }
const first = new Grow(100);
const later = [];
for (let i = 0; i < 20; i++) later.push(new Grow(i));
function countP(o, n) { let c = 0; for (let i = 0; i < n; i++) { if (o.p5 === TAG) c++; if (o.p4 === TAG) c += 2; c += o.p1; } return c; }
{
  let ok = true;
  for (let r = 0; r < 300; r++) {
    const o = later[r % 20];
    if (countP(o, 100) !== 100 * (3 + o.p1)) { ok = false; check('grow round ' + r, countP(o, 100), 100 * (3 + o.p1)); break; }
  }
  check('grow', ok, true);
  check('first', countP(first, 100), 100 * 104);
  check('first again', countP(first, 100), 100 * 104);
}

// a prototype changed between entries: a property shadowed one level up, the value then deleted, a method replaced
class Base { constructor(v) { this.v = v; } m() { return 1; } }
Base.prototype.k = 1;
class Mid extends Base {}
class Leaf extends Mid {}
function sumK(o, n) { let s = 0; for (let i = 0; i < n; i++) s += o.k + o.v; return s; }
function sumM(o, n) { let s = 0; for (let i = 0; i < n; i++) s += o.m() + o.v; return s; }
{
  const leaf = new Leaf(2);
  let ok = true;
  for (let r = 0; r < 300; r++) {
    if (sumK(leaf, 100) !== 300) { ok = false; check('k round ' + r, sumK(leaf, 100), 300); break; }
    if (sumM(leaf, 100) !== 300) { ok = false; check('m round ' + r, sumM(leaf, 100), 300); break; }
  }
  check('k', ok, true);
  Mid.prototype.k = 5;
  check('k shadowed', sumK(leaf, 100), 700);
  Base.prototype.k = 9;
  check('k base changed', sumK(leaf, 100), 700);
  delete Mid.prototype.k;
  check('k unshadowed', sumK(leaf, 100), 1100);
  Mid.prototype.m = function () { return 4; };
  check('m shadowed', sumM(leaf, 100), 600);
  for (let r = 0; r < 50; r++) sumM(leaf, 100);
  check('m shadowed again', sumM(leaf, 100), 600);
}

// a loop that runs code which changes its receiver's shape (its prototype swapped): what the code before the loop
// knew of it holds in the loop only while the loop's end checks it again
const P1 = { k: TAG }, P2 = { k: 0 };
function swapProto(o) { Object.setPrototypeOf(o, P2); }
function makeP1() { const o = Object.create(P1); o.c = TAG; return o; }
function loopCall(o, n, at) {
  let c = o.c === TAG ? 1 : 0;
  for (let i = 0; i < n; i++) { if (o.k === TAG) c++; if (i === at) swapProto(o); }
  return c;
}
{
  let ok = true;
  for (let r = 0; r < 3000; r++) if (loopCall(makeP1(), 8, -1) !== 9) { ok = false; check('call round ' + r, loopCall(makeP1(), 8, -1), 9); break; }
  check('call', ok, true);
  let wrong = 0;
  for (let r = 0; r < 200; r++) if (loopCall(makeP1(), 8, r & 7) !== 2 + (r & 7)) wrong++;
  check('swapped', wrong, 0);
}

// a join after a branch that swaps the receiver's prototype: the branch's end checks again what the other way knows
function joinRead(o, n, at) {
  let c = 0;
  for (let i = 0; i < n; i++) {
    if (o.c === TAG) c++;
    if (i === at) swapProto(o);
    if (o.k === TAG) c += 2;
  }
  return c;
}
{
  let ok = true;
  for (let r = 0; r < 3000; r++) if (joinRead(makeP1(), 8, -1) !== 24) { ok = false; check('join round ' + r, joinRead(makeP1(), 8, -1), 24); break; }
  check('join', ok, true);
  let wrong = 0;
  for (let r = 0; r < 200; r++) if (joinRead(makeP1(), 8, r & 7) !== 8 + 2 * (r & 7)) wrong++;
  check('join swapped', wrong, 0);
}

console.log(bad === 0 ? 'ok' : 'bad ' + bad);
