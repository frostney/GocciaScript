// an optimized region branches on a compare's flags when the boolean it tests comes from a compare of the same block,
// and does not compute a boolean nothing else reads: equality and order of ints, of doubles (NaN unordered, -0 equal
// to 0), of booleans, under if and if-not, and a compare whose boolean is also stored must keep its value
let bad = 0;
function check(what, got, want) { if (!Object.is(got, want)) { bad++; console.log('FAIL', what, got, want); } }

// doubles: per 4 pairs, equal, NaN and NaN, 0 and -0, 1.5 and 2.5
const DA = new Float64Array([0.5, NaN, 0, 1.5]);
const DB = new Float64Array([0.5, NaN, -0, 2.5]);
function dblEq(n) { let c = 0; for (let i = 0; i < n; i++) { if (DA[i & 3] == DB[i & 3]) c++; } return c; }
function dblNe(n) { let c = 0; for (let i = 0; i < n; i++) { if (DA[i & 3] != DB[i & 3]) c++; } return c; }
function dblSEq(n) { let c = 0; for (let i = 0; i < n; i++) { if (DA[i & 3] === DB[i & 3]) c++; } return c; }
function dblSNe(n) { let c = 0; for (let i = 0; i < n; i++) { if (DA[i & 3] !== DB[i & 3]) c++; } return c; }
function dblNotNe(n) { let c = 0; for (let i = 0; i < n; i++) { if (DA[i & 3] != DB[i & 3]) continue; c++; } return c; }
// order with NaN on either side: 1 < 2 only
const LA = new Float64Array([1, NaN, 3]);
const LB = new Float64Array([2, 2, NaN]);
function dblLt(n) { let c = 0; for (let i = 0; i < n; i++) { const lt = LA[i % 3] < LB[i % 3]; if (lt) c++; } return c; }
function dblGe(n) { let c = 0; for (let i = 0; i < n; i++) { const ge = LA[i % 3] >= LB[i % 3]; if (ge) c++; } return c; }
// ints: (i & 3) and (i >> 2) & 3 equal for 4 of 16
function intEq(n) { let c = 0; for (let i = 0; i < n; i++) { if ((i & 3) == ((i >> 2) & 3)) c++; } return c; }
function intNe(n) { let c = 0; for (let i = 0; i < n; i++) { if ((i & 3) !== ((i >> 2) & 3)) c++; } return c; }
// booleans: i even against i a multiple of 3, equal for 3 of 6
function boolEq(n) { let c = 0; for (let i = 0; i < n; i++) { const p = (i & 1) === 0; const q = i % 3 === 0; if (p == q) c++; } return c; }
// a compare whose boolean is also stored
const flags = [];
function stored(n) {
  let c = 0;
  for (let i = 0; i < n; i++) { const e = DA[i & 3] === DB[i & 3]; if (e) c++; flags[i & 3] = e; }
  return c;
}
for (let r = 0; r < 400; r++) {
  const n = 96 + (r & 3) * 4;
  const q = n / 4;
  if (dblEq(n) !== 2 * q) { check('dblEq ' + r, dblEq(n), 2 * q); break; }
  if (dblNe(n) !== 2 * q) { check('dblNe ' + r, dblNe(n), 2 * q); break; }
  if (dblSEq(n) !== 2 * q) { check('dblSEq ' + r, dblSEq(n), 2 * q); break; }
  if (dblSNe(n) !== 2 * q) { check('dblSNe ' + r, dblSNe(n), 2 * q); break; }
  if (dblNotNe(n) !== 2 * q) { check('dblNotNe ' + r, dblNotNe(n), 2 * q); break; }
  if (dblLt(99) !== 33) { check('dblLt ' + r, dblLt(99), 33); break; }
  if (dblGe(99) !== 0) { check('dblGe ' + r, dblGe(99), 0); break; }
  if (intEq(160) !== 40) { check('intEq ' + r, intEq(160), 40); break; }
  if (intNe(160) !== 120) { check('intNe ' + r, intNe(160), 120); break; }
  if (boolEq(96) !== 48) { check('boolEq ' + r, boolEq(96), 48); break; }
  if (stored(n) !== 2 * q) { check('stored ' + r, stored(n), 2 * q); break; }
  if (flags.join() !== 'true,false,true,false') { check('flags ' + r, flags.join(), 'true,false,true,false'); break; }
}
console.log(bad === 0 ? 'ok' : 'bad ' + bad);
