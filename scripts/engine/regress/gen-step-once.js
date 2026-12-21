// an optimized for-of over a generator checks what cannot change about its iterator (a generator, its next the
// intrinsic one, its template) on the loop's first step only: checked against references computed with next()
// calls for loops entered again with another generator template or an array iterator in the same frame slot,
// a generator closed by the loop's own body (return() or an inner loop over the same generator), a loop over
// a list of generators of two templates, and a loop left by break then entered with another template (each loop
// below does a compare beside its add, so it compiles)
let bad = 0;
function check(what, got, want) { if (!Object.is(got, want)) { bad++; if (bad < 20) console.log('FAIL', what, got, want); } }

function* range(a, b) { for (let i = a; i < b; i++) yield i; }
function* rangeDown(a, b) { for (let i = a; i > b; i--) yield i; }
function* halves(a, b) { for (let i = a; i < b; i++) yield i * 0.5; }
function refSum(it) { let s = 0; for (let r = it.next(); !r.done; r = it.next()) s += r.value; return s; }

function sumOf(it) { let s = 0, c = 0; for (const x of it) { s += x; if (x > 3) c++; } return c >= 0 ? s : -1; }
for (let r = 0; r < 4000; r++) {
  const k = r % 4;
  const make = () => k === 0 ? range(0, 20) : k === 1 ? rangeDown(20, 0) : k === 2 ? halves(0, 20) : [1, 2, 3, 4, 5].values();
  check('reentered ' + r, sumOf(make()), refSum(make()));
}

function sumUntil(g, stop) {
  let s = 0, c = 0;
  for (const x of g) { s += x; if (x > 3) c++; if (x === stop) g.return(); }
  return c >= 0 ? s : -1;
}
for (let r = 0; r < 3000; r++) check('returned ' + r, sumUntil(range(0, 30), r % 25), (r % 25) * (r % 25 + 1) / 2);

function nested(g) {
  let s = 0, c = 0;
  for (const x of g) {
    s += x * 1000;
    if (x > 3) c++;
    for (const y of g) { s += y; if (y % 4 === 3) break; }
  }
  return c >= 0 ? s : -1;
}
function refNested(n) {
  // the inner loop's break closes the generator: the outer loop's next step finds it done
  const it = range(0, n);
  let s = 0;
  const a = it.next();
  if (a.done) return 0;
  s += a.value * 1000;
  for (let r = it.next(); !r.done; r = it.next()) { s += r.value; if (r.value % 4 === 3) break; }
  return s;
}
for (let r = 0; r < 3000; r++) check('nested ' + r, nested(range(0, r % 20)), refNested(r % 20));

function sumAll(gens) {
  let s = 0, c = 0;
  for (const g of gens) for (const x of g) { s += x; if (x > 3) c++; }
  return c >= 0 ? s : -1;
}
for (let r = 0; r < 2000; r++) {
  const mk = () => [range(0, 10), rangeDown(10, 0), range(0, r % 9), halves(0, 6), rangeDown(r % 7, 0)];
  let want = 0;
  for (const g of mk()) want += refSum(g);
  check('list ' + r, sumAll(mk()), want);
}

// a loop left by break keeps its bit set: the next entry into it, with another template, must clear it
function firstOver(it, lim) {
  let s = 0, c = 0;
  for (const x of it) { s += x; if (x > lim) break; if (x > 3) c++; }
  return c >= 0 ? s : -1;
}
function refFirstOver(it, lim) {
  let s = 0;
  for (let r = it.next(); !r.done; r = it.next()) { s += r.value; if (r.value > lim) break; }
  return s;
}
const makers = [() => range(0, 30), () => rangeDown(30, 0), () => halves(0, 30)];
const lims = [8, 40, 8];
for (let r = 0; r < 4000; r++) {
  const k1 = r % 3, k2 = (r + 1 + (r >> 2) % 2) % 3;
  const g1 = makers[k1](), g2 = makers[k2]();
  const w1 = refFirstOver(makers[k1](), lims[k1]), w2 = refFirstOver(makers[k2](), lims[k2]);
  const a = firstOver(g1, lims[k1]);
  const b = firstOver(g2, lims[k2]);
  check('break first ' + r, a, w1);
  check('break then ' + r, b, w2);
}

console.log(bad === 0 ? 'ok' : 'bad ' + bad);
