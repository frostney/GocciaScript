// the optimizing tier checks a receiver's inline capacity once, at its first get in a block, for the highest slot
// the later gets of that receiver in the block read, and reads those inline. Objects of one shape can hold their
// later properties inline or in their overflow store (a literal's are inline, the same properties added one by
// one to an empty object past its first four are not); each case here reads the last properties of both kinds,
// first only inline ones (the check compiled), then mixed.
// Every result is checked against a reference computed without the function under test
let bad = 0;
function check(what, got, want) { if (!Object.is(got, want)) { bad++; if (bad < 20) console.log('FAIL', what, got, want); } }

function wide(i) { return { a: i, b: 1, c: 2, d: 3, e: 4, f: 5, g: 6, h: 7 }; }
function grown(i) { const o = {}; o.a = i; o.b = 1; o.c = 2; o.d = 3; o.e = 4; o.f = 5; o.g = 6; o.h = 7; return o; }
function ends(o) { return o.a + o.h + o.g; }
function each(objs) { let s = 0; for (let i = 0; i < objs.length; i++) { const o = objs[i]; s += o.a + o.h + o.g; } return s; }
function inlineOnly(n) { const objs = []; for (let i = 0; i < n; i++) objs.push(wide(i)); return objs; }
function mixed(n) { const objs = []; for (let i = 0; i < n; i++) objs.push(i & 1 ? grown(i) : wide(i)); return objs; }
const A = inlineOnly(2000), M = mixed(2000);
const want = 2000 * 1999 / 2 + 2000 * 13;
for (let r = 0; r < 40; r++) {
  const objs = r < 20 ? A : M;
  check('each ' + r, each(objs), want);
  let s = 0;
  for (let i = 0; i < objs.length; i++) s += ends(objs[i]);
  check('ends ' + r, s, want);
}

console.log(bad === 0 ? 'ok' : 'FAILED ' + bad);
if (bad) throw new Error('opt-inline-cap: ' + bad + ' failures');
