// in a loop that stores nothing, the optimizing tier reads an inlined call's callee (a prototype's method, an
// upvalue, a global) on the loop's first pass only and takes it from the site's cell after that; the site's guard
// then skips its compare (its code right after the read: only the first pass's read reaches the compare). Each
// function here keeps its loop store-free while the callee it reads changes between runs (another closure of the
// same function, with other captured values), or stores inside the loop (the callee replaced part way: the loop is
// not quiet), or reads an own property whose closure differs per receiver. Room for the inlined callees' registers
// and frames is checked once at the region's entry: recursion runs to the register stack's limit and to the frame
// limit with inlined callees that deopt there.
// Every result is checked against a reference computed without the function under test
let bad = 0;
function check(what, got, want) { if (!Object.is(got, want)) { bad++; if (bad < 20) console.log('FAIL', what, got, want); } }

function makeAdder(k) { return function (x) { return x + k; }; }
function doubler(x) { return x * 2; }
const add1 = makeAdder(1);

// a prototype's method, replaced between runs by another function, then by other closures of the same function
function Box() {}
Box.prototype.m = makeAdder(1);
function protoLoop(b, n) { let s = 0; for (let i = 0; i < n; i++) s += b.m(i); return s; }
{
  const b = new Box();
  for (let r = 0; r < 48; r++) {
    if (r >= 8 && r < 16) { Box.prototype.m = doubler; check('proto other ' + r, protoLoop(b, 3000), 3000 * 2999); continue; }
    const k = r < 8 ? 1 : (r >> 3) + 1;
    Box.prototype.m = r < 8 ? add1 : makeAdder(k);
    check('proto ' + r, protoLoop(b, 3000), 3000 * 2999 / 2 + 3000 * k);
  }
}

// the method stored inside the loop every 256 passes (a store: the loop reads it on every pass), the same closure
// while the loop is compiled, then another one
function Cell2() {}
Cell2.prototype.m = add1;
function protoStoreLoop(c, n, next) {
  let s = 0;
  for (let i = 0; i < n; i++) { s += c.m(i); if ((i & 255) === 255) Cell2.prototype.m = next; }
  return s;
}
// (i & 255) === 255 first at i = 255: passes 0 - 255 add 1, the rest add k
const storeWant = (n, k) => n * (n - 1) / 2 + 256 + (n - 256) * k;
{
  const c = new Cell2();
  for (let r = 0; r < 40; r++) {
    const k = r < 20 ? 1 : r;
    Cell2.prototype.m = add1;
    check('proto store ' + r, protoStoreLoop(c, 3000, k === 1 ? add1 : makeAdder(k)), storeWant(3000, k));
  }
}

// a closed upvalue: two closures of one function, each with its own callee
function makeUpvLoop(h) { return function (n) { let s = 0; for (let i = 0; i < n; i++) s += h(i); return s; }; }
{
  const loops = [makeUpvLoop(makeAdder(3)), makeUpvLoop(doubler), makeUpvLoop(makeAdder(10)), makeUpvLoop(makeAdder(100))];
  const want = [2000 * 1999 / 2 + 2000 * 3, 2000 * 1999, 2000 * 1999 / 2 + 2000 * 10, 2000 * 1999 / 2 + 2000 * 100];
  for (let r = 0; r < 64; r++) {
    const j = (r >> 2) % 4;
    check('upv ' + r, loops[j](2000), want[j]);
  }
}

// a closed upvalue called with no arguments (its guard's code right after its read): each loop closure's callee a
// function of its own
function makeUpvLoop0(h) { return function (n) { let s = 0; for (let i = 0; i < n; i++) s += h(); return s; }; }
{
  const fs = [() => 1, () => 2, () => 30, () => 400];
  const loops = fs.map(makeUpvLoop0);
  for (let r = 0; r < 64; r++) {
    const j = (r >> 2) % 4;
    check('upv no args ' + r, loops[j](2000), 2000 * fs[j]());
  }
}

// an upvalue replaced inside the loop that reads it
function upvStoreRun(n, at) {
  let h = makeAdder(1);
  const loop = () => { let s = 0; for (let i = 0; i < n; i++) { s += h(i); if (i === at) h = makeAdder(7); } return s; };
  return loop();
}
for (let r = 0; r < 40; r++) {
  const at = 300 + r * 41;
  check('upv store ' + r, upvStoreRun(2500, at), 2500 * 2499 / 2 + (at + 1) + (2500 - at - 1) * 7);
}

// a global function, replaced between runs and inside the loop
var gfn = makeAdder(1);
function globalLoop(n) { let s = 0; for (let i = 0; i < n; i++) s += gfn(i); return s; }
function globalStoreLoop(n, next) {
  let s = 0;
  for (let i = 0; i < n; i++) { s += gfn(i); if ((i & 255) === 255) gfn = next; }
  return s;
}
for (let r = 0; r < 48; r++) {
  if (r >= 8 && r < 16) { gfn = doubler; check('global other ' + r, globalLoop(3000), 3000 * 2999); continue; }
  const k = r < 8 ? 1 : (r >> 3) + 1;
  gfn = r < 8 ? add1 : makeAdder(k);
  check('global ' + r, globalLoop(3000), 3000 * 2999 / 2 + 3000 * k);
}
for (let r = 0; r < 40; r++) {
  const k = r < 20 ? 1 : r;
  gfn = add1;
  check('global store ' + r, globalStoreLoop(3000, k === 1 ? add1 : makeAdder(k)), storeWant(3000, k));
}

// an own property of receivers that share a shape: one closure on all of them while the loop is compiled, then a
// different closure on some
function ownLoop(objs, n) { let s = 0; for (let i = 0; i < n; i++) s += objs[i & 7].f(i); return s; }
{
  const same = [], mixed = [];
  for (let j = 0; j < 8; j++) { same.push({ f: add1 }); mixed.push({ f: j < 4 ? add1 : makeAdder(j) }); }
  let want = 0;
  for (let i = 0; i < 3000; i++) want += i + (((i & 7) < 4) ? 1 : (i & 7));
  for (let r = 0; r < 20; r++) check('own same ' + r, ownLoop(same, 3000), 3000 * 2999 / 2 + 3000);
  for (let r = 0; r < 20; r++) check('own mixed ' + r, ownLoop(mixed, 3000), want);
}

// room at the entry: recursion to the register stack's limit (wide frames), each level calling an inlined callee
// with many registers, then to the frame limit (narrow frames) with an inlined callee that deopts near it
function wideCallee(x) {
  let a0 = x, a1 = a0 + 1, a2 = a1 + 1, a3 = a2 + 1, a4 = a3 + 1, a5 = a4 + 1, a6 = a5 + 1, a7 = a6 + 1;
  let a8 = a7 + 1, a9 = a8 + 1, a10 = a9 + 1, a11 = a10 + 1, a12 = a11 + 1, a13 = a12 + 1, a14 = a13 + 1;
  return a14 - a0;
}
function wideRec(n) {
  let c0 = n, c1 = c0, c2 = c1, c3 = c2, c4 = c3, c5 = c4, c6 = c5, c7 = c6, c8 = c7, c9 = c8;
  let c10 = c9, c11 = c10, c12 = c11, c13 = c12, c14 = c13, c15 = c14, c16 = c15, c17 = c16, c18 = c17, c19 = c18;
  let c20 = c19, c21 = c20, c22 = c21, c23 = c22, c24 = c23, c25 = c24, c26 = c25, c27 = c26, c28 = c27, c29 = c28;
  const v = wideCallee(c29);
  if (n === 0) return v;
  return wideRec(n - 1) + v;
}
function narrowCallee(x) { return x + 1; }
function narrowRec(n, upto, odd) {
  const v = narrowCallee(n <= upto ? odd : n);
  const w = narrowCallee(n) * narrowCallee(n + 1) - narrowCallee(n * 2);
  if (n === 0) return 0;
  return narrowRec(n - 1, upto, odd) + (typeof v === 'number' ? 1 : 2) + (w - n * n - n);
}
function deepest(f) {
  let lo = 1, hi = 1;
  for (;;) { try { f(hi); lo = hi; hi *= 2; } catch (e) { if (!(e instanceof RangeError)) throw e; break; } if (hi > 1e7) return hi; }
  while (hi - lo > 1) { const mid = (lo + hi) >> 1; try { f(mid); lo = mid; } catch (e) { if (!(e instanceof RangeError)) throw e; hi = mid; } }
  return lo;
}
for (let i = 0; i < 300; i++) check('wide warm ' + i, wideRec(20), 21 * 14);
for (let i = 0; i < 300; i++) check('narrow warm ' + i, narrowRec(20, -1, 0), 40);
{
  const d = deepest(wideRec);
  check('wide deep', wideRec(d), (d + 1) * 14);
  // the deepest frames at other offsets from the stack's end (each padding frame moves wideRec's frames a little)
  const pad = (k, f) => (k === 0 ? f() : pad(k - 1, f));
  for (let off = 1; off < 24; off++)
    for (let back = 0; back < 3; back++) {
      let got;
      try { got = pad(off, () => wideRec(d - back)); } catch (x) { got = x instanceof RangeError ? 'range' : x; }
      check('wide offset ' + off + ' ' + back, got === 'range' || got === (d - back + 1) * 14, true);
    }
  for (let r = 0; r < 5; r++) {
    let e = null;
    try { wideRec(d + 1 + r); } catch (x) { e = x; }
    check('wide past ' + r, e instanceof RangeError, true);
  }
  check('wide after', wideRec(100), 101 * 14);
}
{
  const d = deepest((n) => narrowRec(n, -1, 0));
  for (let r = 0; r < 5; r++) {
    let got;
    try { got = narrowRec(d - r, 3, 'x'); } catch (x) { got = x instanceof RangeError ? 'range' : x; }
    check('narrow deopt ' + r, got === 'range' || got === 2 * (d - r) + 3, true);
  }
  check('narrow after', narrowRec(1000, -1, 0), 2000);
}

console.log(bad === 0 ? 'ok' : 'FAILED ' + bad);
if (bad) throw new Error('opt-callee-once: ' + bad + ' failures');
