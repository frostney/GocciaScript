// the baseline's add, subtract, multiply, add-a-constant and number compares mark their instruction's feedback
// when they take the double path, and a double stored into a property (interpreted, baseline or a cache fill)
// marks that property of the shape, so the optimizing tier reads those operands and properties as doubles from its
// first compilation. Each function here sees doubles in baseline code first, then ints, -0, NaN, strings and values used
// as indexes, and every result is checked against a reference computed without the function under test.
// GOCCIA_OPTLOG=1 shows no unbox deopt (fb 8) at the arithmetic the baseline saw doubles at first
let bad = 0;
function check(what, got, want) { if (!Object.is(got, want)) { bad++; if (bad < 20) console.log('FAIL', what, got, want); } }

function add(a, b) { return a + b; }
function sub(a, b) { return a - b; }
function mul(a, b) { return a * b; }
function addK(a) { return a + 3; }
function lt(a, b) { return a < b; }
function ge(a, b) { return a >= b; }
function branch(a, b) { if (a > b) return 1; return 2; }
function loopSum(xs) { let s = 0; for (let i = 0; i < xs.length; i++) s = s + xs[i] * 2; return s; }

const vals = [0.5, -1.25, 3, 0, -0, 7, NaN, Infinity, -Infinity, 2147483647, -2147483648, 1e300, -3];
for (let i = 0; i < 6000; i++) {
  // doubles only at first, then everything
  const a = i < 1500 ? i + 0.5 : vals[i % vals.length];
  const b = i < 1500 ? 0.25 - i : vals[(i * 7 + 3) % vals.length];
  check('add ' + i, add(a, b), a + b);
  check('sub ' + i, sub(a, b), a - b);
  check('mul ' + i, mul(a, b), a * b);
  check('addK ' + i, addK(a), a + 3);
  check('lt ' + i, lt(a, b), a < b);
  check('ge ' + i, ge(a, b), a >= b);
  check('branch ' + i, branch(a, b), a > b ? 1 : 2);
}
// -0 from int operands once the operands are read as doubles; overflow past int32
for (let i = 0; i < 3000; i++) {
  check('mul -0 ' + i, mul(0, -(i + 1)), -0);
  check('add -0 ' + i, add(-0, -0), -0);
  check('mul big ' + i, mul(65536 + i, 65536), (65536 + i) * 65536);
  check('sub ovf ' + i, sub(-2147483648, i + 1), -2147483649 - i);
}
// strings through an add marked double
for (let i = 0; i < 2000; i++) check('add str ' + i, add('x', i), 'x' + i);
// a sum that turns int after its doubles is still usable as an index
const tbl = [10, 20, 30, 40, 50, 60, 70, 80];
function idx(a, b) { return tbl[add(a, b)]; }
for (let i = 0; i < 4000; i++) {
  const a = i < 1500 ? 0.5 : (i & 3);
  const b = i < 1500 ? 1.5 : ((i >> 2) & 3);
  check('idx ' + i, idx(a, b), tbl[a + b]);
}
// a hot loop whose elements are doubles in baseline, ints later
const ds = [], is = [];
for (let i = 0; i < 64; i++) { ds.push(i + 0.5); is.push(i); }
let dsRef = 0, isRef = 0;
for (let i = 0; i < 64; i++) { dsRef += (i + 0.5) * 2; isRef += i * 2; }
for (let r = 0; r < 300; r++) {
  check('loop d ' + r, loopSum(ds), dsRef);
  check('loop i ' + r, loopSum(is), isRef);
}
// fields of one shape: a double field first, then the int field of the same shape read for an index and a shift
class P { constructor(x, n) { this.x = x; this.n = n; } }
function useP(p) { return p.x * 2 + tbl[p.n] + (p.n << 1); }
for (let i = 0; i < 4000; i++) {
  const p = new P(i < 1500 ? i + 0.25 : i, i & 7);
  check('field ' + i, useP(p), p.x * 2 + tbl[p.n] + ((i & 7) << 1));
}
// a property read that feeds a multiply the baseline saw doubles at is read as a double: later ints, strings,
// undefined and an object with a valueOf still give the generic results
function scale(c, f) { return c.v * f; }
for (let i = 0; i < 5000; i++) {
  const v = i < 1500 ? i + 0.5 : [i, '3', undefined, { valueOf() { return 2; } }, -0, NaN][i % 6];
  const c = { v };
  check('scale ' + i, scale(c, 2), v * 2);
}
// a compare of such a read in a hot loop (the shape of a material's gloss > 0)
function countPos(xs) { let n = 0; for (let i = 0; i < xs.length; i++) if (xs[i].g > 0) n++; return n; }
const gs = [];
for (let i = 0; i < 50; i++) gs.push({ g: i % 3 === 0 ? 1.5 : (i % 3 === 1 ? 2 : -1) });
let gsRef = 0;
for (let i = 0; i < 50; i++) if (i % 3 !== 2) gsRef++;
for (let r = 0; r < 400; r++) check('countPos ' + r, countPos(gs), gsRef);
gs.push({ g: '7' }, { g: 0 }, { g: -0.5 });
for (let r = 0; r < 50; r++) check('countPos mixed ' + r, countPos(gs), gsRef + 1);
// a field a subclass's objects share with their base class, a double stored into it in the base's constructor for
// one object only (the shape of a material's gloss): reads through the subclasses' shapes, ints, then the double
class M { g = 0; k = 0; constructor(g, k) { this.g = g; this.k = k; } }
class SM extends M { c = 1; constructor(g, k) { super(g, k); } }
class CM extends M { d = 2; e = 3; constructor(g, k) { super(g, k); } }
const ms = [new SM(2, 1), new CM(1, 2), new SM(3, 3)];
const rare = new SM(1.5, 4);
function shine(m) { return 10 ** (m.g + 1) + tbl[m.k]; }
for (let i = 0; i < 3000; i++) {
  const m = i < 2500 ? ms[i % 3] : (i & 1 ? rare : ms[i % 3]);
  check('shine ' + i, shine(m), 10 ** (m.g + 1) + tbl[m.k]);
}
// an int field next to it stays usable as an index and in bitwise math, and stores of ints after doubles read back
for (let i = 0; i < 3000; i++) {
  const m = ms[i % 3];
  m.g = i < 1500 ? (i % 5) + 0.5 : i % 5;
  check('back ' + i, (m.g * 2) + (m.k << 2) + tbl[m.k], ((i < 1500 ? (i % 5) + 0.5 : i % 5) * 2) + (m.k << 2) + tbl[m.k]);
}
// an add in an inlined callee that the region embeds (strings as well as doubles reach it): its double path runs
// the baseline's code at a virtual instruction past the caller's own, which marks nothing
function join(a, b) { return a + b; }
function joinAll(n) {
  let s = 0, t = '';
  for (let i = 0; i < n; i++) { s = join(s, i + 0.5); if ((i & 63) === 0) t = join(t, 'x'); }
  return s + t.length;
}
const joinRef = (n) => { let s = 0, l = 0; for (let i = 0; i < n; i++) { s += i + 0.5; if ((i & 63) === 0) l++; } return s + l; };
for (let r = 0; r < 60; r++) check('joinAll ' + r, joinAll(2000), joinRef(2000));

console.log(bad === 0 ? 'ok' : 'FAILED ' + bad);
if (bad) throw new Error('jit-double-feedback: ' + bad + ' failures');
