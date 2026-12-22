// an optimized for-of over a generator whose step has a typed direct copy runs a copy of that step inline (no
// stub, frame or call): checked against references computed without generators for ints, a site that sees
// another generator template (one with the same code layout too), an add that overflows int32 inside the step (a bail), double bounds (the entry
// checks fail), a loop left by break (the generator closed: next() then done), a generator with two yields (each
// step from the other one), a
// generator that yields an object held across steps, and long-lived generators whose state arrays grow old
// (each loop below does a compare beside its add: a loop of the add alone is not worth an optimized region)
let bad = 0;
function check(what, got, want) { if (!Object.is(got, want)) { bad++; if (bad < 20) console.log('FAIL', what, got, want); } }

function* range(a, b, step = 1) { for (let i = a; i < b; i += step) yield i; }
function refRange(a, b, step = 1) { const o = []; for (let i = a; i < b; i += step) o.push(i); return o; }
function* halves(a, b) { for (let i = a; i < b; i++) yield i * 0.5; }
function* twoYields(n) { for (let i = 0; i < n; i++) { yield i; yield 100 - i; } }
function* rangeDown(a, b, step = 1) { for (let i = a; i > b; i -= step) yield i; }
function* holdObj(o, n) { for (let i = 0; i < n; i++) { const x = o; yield x; } }
function sumOf(it) { let s = 0, c = 0; for (const x of it) { s += x; if (x > 3) c++; } return c >= 0 ? s : -1; }
function sumN(it, n) { let s = 0, c = 0; for (const x of it) { s += x; if (++c >= n) break; } return s; }
function sumTwo(it) { let s = 0, c = 0; for (const x of it) { s += x; if (x > 3) c++; } return c >= 0 ? s : -1; }
function sumMixed(it) { let s = 0, c = 0; for (const x of it) { s += x; if (x > 3) c++; } return c >= 0 ? s : -1; }
function refSum(a) { let s = 0; for (const x of a) s += x; return s; }
function countObj(it, o) { let c = 0; for (const x of it) if (x === o) c++; return c; }

for (let r = 0; r < 3000; r++) check('ints ' + r, sumOf(range(0, r % 50)), refSum(refRange(0, r % 50)));
for (let r = 0; r < 3000; r++) {
  if (r % 7 === 0) check('halves ' + r, sumOf(halves(0, 20)), 95);
  else check('mixed ints ' + r, sumOf(range(0, 20)), 190);
}
for (let r = 0; r < 600; r++)
  check('overflow ' + r, sumOf(range(2147483640, 2147483650)), refSum(refRange(2147483640, 2147483650)));
for (let r = 0; r < 600; r++) check('doubles ' + r, sumOf(range(0.5, 10.5)), refSum(refRange(0.5, 10.5)));
for (let r = 0; r < 600; r++) check('step 3 ' + r, sumOf(range(r, r + 40, 3)), refSum(refRange(r, r + 40, 3)));
for (let r = 0; r < 2000; r++) {
  const g = range(0, 10);
  const first = sumN(g, 5);
  const rest = [];
  for (let v = g.next(); !v.done; v = g.next()) rest.push(v.value);
  check('break ' + r, first + '|' + rest.join(','), '10|');
}
for (let r = 0; r < 1000; r++) check('two yields ' + r, sumTwo(twoYields(r % 30)), 100 * (r % 30));
for (let r = 0; r < 3000; r++) {
  if (r % 5 === 0) check('same layout ' + r, sumMixed(rangeDown(20, 0)), 210);
  else check('beside it ' + r, sumMixed(range(0, 20)), 190);
}
const box = { k: 1 };
for (let r = 0; r < 1000; r++) check('object ' + r, countObj(holdObj(box, 25), box), 25);
// long-lived generators: each one's loop allocates as it goes, so its state array is promoted mid-loop
let total = 0, want = 0;
function longSum(n) {
  let s = 0;
  const keep = [];
  for (const x of range(0, n)) {
    s += x;
    keep.push({ x, s: 'v' + (x & 7) });
    if (keep.length > 200) keep.length = 0;
  }
  return s;
}
for (let round = 0; round < 30; round++) { total += longSum(4000 + round); want += (4000 + round) * (3999 + round) / 2; }
check('long-lived', total, want);

console.log(bad === 0 ? 'ok' : 'bad ' + bad);
