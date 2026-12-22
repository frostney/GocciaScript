// an optimized quiet for-of over a generator whose typed step leaves its entry checks true runs a copy of the step
// with no checks once a step has run: checked against references computed with next() calls for a step that
// writes a non-int into a register its entry checks (the copy must not run), a step that ends at another yield
// (the copy must not run), a step that overflows (a bail: the next step checks everything again), a loop whose
// body steps the generator itself, and a step that copies pointers between its registers while the loop
// allocates (its stores need no write barrier)
let bad = 0;
function check(what, got, want) { if (!Object.is(got, want)) { bad++; if (bad < 20) console.log('FAIL', what, got, want); } }
function refList(it, cap) { const out = []; for (let r = it.next(); !r.done && out.length <= cap; r = it.next()) out.push(r.value); return out.join(','); }

// a goes undefined once i passes lim: i + a is NaN from then on, so the step is no longer an int step
function* drift(n, lim) { let i = 0; let a = 1; while (i < n) { yield i; i = i + a; if (i > lim) a = undefined; } }
function sumCap(g, cap) { let s = 0, c = 0; for (const x of g) { s += x; c++; if (c > cap) break; } return s; }
function refSumCap(it, cap) { let s = 0, c = 0; for (let r = it.next(); !r.done; r = it.next()) { s += r.value; c++; if (c > cap) break; } return s; }
for (let r = 0; r < 3000; r++) {
  const lim = 5 + r % 40;
  check('drift ' + r, sumCap(drift(100, lim), 80), refSumCap(drift(100, lim), 80));
}

// two yields: a step from the first ends at the second
function* pairs(n) { let i = 0; while (i < n) { yield i; i = i + 1; yield i + 1000; } }
function sumPairs(g) { let s = 0, c = 0; for (const x of g) { s = s * 3 + x; s = s % 1000003; c++; if (c > 200) break; } return s; }
function refPairs(it) { let s = 0, c = 0; for (let r = it.next(); !r.done; r = it.next()) { s = s * 3 + r.value; s = s % 1000003; c++; if (c > 200) break; } return s; }
for (let r = 0; r < 3000; r++) check('pairs ' + r, sumPairs(pairs(r % 60)), refPairs(pairs(r % 60)));

// an overflow mid-loop: the step bails to the generic code, then goes on as a double
function* nearMax(a, n) { let i = a; let k = 0; while (k < n) { yield i; i = i + 1; k = k + 1; } }
function sumNear(g) { let s = 0, c = 0; for (const x of g) { s += x - 2147483600; c++; if (c > 500) break; } return s; }
function refNear(it) { let s = 0, c = 0; for (let r = it.next(); !r.done; r = it.next()) { s += r.value - 2147483600; c++; if (c > 500) break; } return s; }
for (let r = 0; r < 2000; r++) check('overflow ' + r, sumNear(nearMax(2147483600 + r % 40, 100)), refNear(nearMax(2147483600 + r % 40, 100)));

// the loop's body steps the same generator through a setter
function* plain(n) { let i = 0; while (i < n) { yield i; i = i + 1; } }
function viaSetter(g) {
  const o = { set p(v) { if (v % 7 === 3) g.next(); } };
  let s = 0, c = 0;
  for (const x of g) { s = s * 3 + x; s = s % 1000003; o.p = x; c++; if (c > 300) break; }
  return s;
}
function refSetter(n) {
  const g = plain(n);
  let s = 0, c = 0;
  for (let r = g.next(); !r.done; r = g.next()) { s = s * 3 + r.value; s = s % 1000003; if (r.value % 7 === 3) g.next(); c++; if (c > 300) break; }
  return s;
}
for (let r = 0; r < 2000; r++) check('setter ' + r, viaSetter(plain(r % 80)), refSetter(r % 80));

// pointers moved between the step's own registers while the loop allocates
function* movPtr(n, o) { let i = 0; let p = o; let q = o; while (i < n) { yield i; q = p; p = q; i = i + 1; } }
function churn(g) { let s = 0, keep = null; for (const x of g) { s += x; keep = { x, next: keep }; if (x % 50 === 0) keep = null; } return s; }
for (let r = 0; r < 300; r++) { const n = 200 + r; check('movPtr ' + r, churn(movPtr(n, { r })), n * (n - 1) / 2); }

console.log(bad === 0 ? 'ok' : 'bad ' + bad);
