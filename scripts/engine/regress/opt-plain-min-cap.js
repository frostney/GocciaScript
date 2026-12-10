// the optimizing tier reads and writes the first PLAIN_MIN_CAP (4) slots of an object it checked to be plain with
// no inline capacity check: every plain object has at least four inline slots, including those the engine makes
// with fewer properties (iterator results), which share shapes with literals. Objects of
// other kinds (a Date has no inline slot) keep the check, and a value that is not an object still fails the
// receiver's pointer check. Every result is checked against a reference computed without the function under test
let bad = 0;
function check(what, got, want) { if (!Object.is(got, want)) { bad++; if (bad < 20) console.log('FAIL', what, got, want); } }

// iterator results (a generator's, an array iterator's) with properties added past their own, read from slots 2
// and 3:
// first only literals of the same shape (the code compiled), then mixed
function* gen() { for (let i = 0; ; i++) yield i; }
const g = gen();
function made(i) {
  const r = i % 4 < 2 ? g.next() : [i].values().next();
  r.value = 0; r.done = false; r.x = i; r.y = 2 * i;
  return r;
}
function lit(i) { return { value: 0, done: false, x: i, y: 2 * i }; }
function xy(o) { return o.x + o.y; }
function sumXY(objs) { let s = 0; for (let i = 0; i < objs.length; i++) s += xy(objs[i]); return s; }
const L = [], M = [];
for (let i = 0; i < 2000; i++) { L.push(lit(i)); M.push(i & 1 ? made(i) : lit(i)); }
const wantXY = 3 * (2000 * 1999 / 2);
for (let r = 0; r < 40; r++) check('xy ' + r, sumXY(r < 20 ? L : M), wantXY);

// a polymorphic read of slot 3 of one shape and slot 1 of another
function swapped(i) { return { x: i, y: 2 * i, value: 0, done: false }; }
const P = [], PM = [];
for (let i = 0; i < 2000; i++) { P.push(i & 1 ? swapped(i) : lit(i)); PM.push(i & 1 ? swapped(i) : (i & 2 ? made(i) : lit(i))); }
function polyY(objs) { let s = 0; for (let i = 0; i < objs.length; i++) s += objs[i].y; return s; }
for (let r = 0; r < 40; r++) check('polyY ' + r, polyY(r < 20 ? P : PM), 2000 * 1999);

// writes after a read (the receiver known plain): slots 2 and 3, read back without the function under test
function bump(o) { o.x = o.x + 1; o.y = o.y + 1; }
function bumpAll(objs) { for (let i = 0; i < objs.length; i++) bump(objs[i]); }
const B = [];
for (let i = 0; i < 2000; i++) B.push(i & 1 ? made(i) : lit(i));
for (let r = 0; r < 40; r++) bumpAll(B);
let bs = 0;
for (let i = 0; i < B.length; i++) bs += B[i].x + B[i].y;
check('bump', bs, wantXY + 2000 * 80);

// Dates (no inline slot) with properties added: their slots are in the overflow store, read and written
function dated(i, swap) { const d = new Date(0); if (swap) { d.b = 2 * i; d.a = i; } else { d.a = i; d.b = 2 * i; } return d; }
const D = [], DP = [];
for (let i = 0; i < 2000; i++) { D.push(dated(i, false)); DP.push(dated(i, i & 1)); }
function dab(o) { return o.a + o.b; }
function sumD(objs) { let s = 0; for (let i = 0; i < objs.length; i++) s += dab(objs[i]); return s; }
function polyB(objs) { let s = 0; for (let i = 0; i < objs.length; i++) s += objs[i].b; return s; }
function bumpD(objs) { for (let i = 0; i < objs.length; i++) { const o = objs[i]; o.b = o.b + 1; } }
for (let r = 0; r < 40; r++) {
  check('dates ' + r, sumD(D), wantXY);
  check('datesPoly ' + r, polyB(DP), 2000 * 1999);
}
for (let r = 0; r < 40; r++) bumpD(D);
let ds = 0;
for (let i = 0; i < D.length; i++) ds += D[i].b;
check('bumpD', ds, 2000 * 1999 + 2000 * 40);

// a read whose receiver is sometimes not an object, in a loop (compiled while every receiver is one): the pointer
// check sends the others to the generic path
function sumX(vals) {
  let s = 0, u = 0;
  for (let i = 0; i < vals.length; i++) { const x = vals[i].x; if (x === undefined) u++; else s += x; }
  return s + u * 1e7;
}
const odd = [5, 1.5, true, 'ab', Symbol('s'), 7n, null === null];
const OV = [], OM = [];
let wantM = 0;
for (let i = 0; i < 2000; i++) {
  OV.push(L[i]);
  if (i % 7) { OM.push(L[i]); wantM += i; } else { OM.push(odd[i % odd.length]); wantM += 1e7; }
}
for (let r = 0; r < 40; r++) check('sumX ' + r, sumX(r < 20 ? OV : OM), r < 20 ? 2000 * 1999 / 2 : wantM);

console.log(bad === 0 ? 'ok' : 'FAILED ' + bad);
if (bad) throw new Error('opt-plain-min-cap: ' + bad + ' failures');
