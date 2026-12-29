// what an exit from an optimized region writes back to the frame:
// - a local that only the exit of an embedded instruction reads (a for-of loop's iterator step whose list ends) must
//   not wait for it in a register that the instruction's call overwrites (#3853)
// - a local that only a branch the region left out reads must be written back when a failed guard takes that branch
//   (#3859)
let bad = 0;
function check(what, got, want) { if (!Object.is(got, want)) { bad++; if (bad < 20) console.log('FAIL', what, got, want); } }
const list = [3, 1, 4, 1, 5];

function int(n, list) {
  let v = 0, last = 2, half = 0;
  for (const x of list) {
    half = v * 0.5;
    try { last = n; } catch (e) {}
    v = (v * 3 + x) % 1009;
  }
  return last + ',' + half;
}
function double(n, list) {
  let v = 0, last = 0.25, half = 0;
  for (const x of list) {
    half = v * 0.5;
    try { last = n; } catch (e) {}
    v = (v * 3 + x) % 1009;
  }
  return last + ',' + half;
}
function several(n, list) {
  let v = 0, half = 0, a = 1, b = 2, c = 3, d = 4;
  for (const x of list) {
    half = v * 0.5;
    try { a = n; b = n + 1; c = n + 2; d = n + 3; } catch (e) {}
    v = (v * 3 + x) % 1009;
  }
  return [a, b, c, d, half].join();
}
// the values are the function's parameters, which nothing in the loop reads or writes
function untouched(list, p, q, r) {
  let v = 0, half = 0, t = 0;
  for (const x of list) {
    half = v * 0.5;
    try { t = x; } catch (e) {}
    v = (v * 3 + x) % 1009;
  }
  return [p, q, r, t, half].join();
}
function catchAssigns(n, list) {
  let v = 0, last = 2, half = 0;
  for (const x of list) {
    half = v * 0.5;
    try { last = n; } catch (e) { last = 0; }
    v = (v * 3 + x) % 1009;
  }
  return last + ',' + half;
}
// no try: the loop is compiled whole, and its back edge does not keep the values either
let sink = 0;
const store = z => { sink = z; };
function wholeLoop(p, q, list) {
  let a = q, b = 1.5, c = q;
  for (const x of list) { a = c; b = ((b - a) + c) * 0.5 % 977; store(b); a = (((c * x) + (b + a)) | 0) % 1009; }
  return [a, b, c].join();
}
// v is read only by the call in an inlined callee's loop: it must last until the loop's last pass
let expected = 0;
function sees(x) { 'use strict'; try { check('inlined loop', x, expected); } catch (e) {} return 1; }
function other() { 'use strict'; try { sink += 0; } catch (e) {} return 1; }
function expect(k) { 'use strict'; try { expected = (k * 7) ^ 5; } catch (e) {} return 0; }
function inlinedLoop(v, g) { 'use strict'; let i = 0.5, w; do { g(v); w = i ^ 1000; i += 1.25; } while (i < 8.5); return w; }
function inlinesLoop(g, h, e) {
  'use strict';
  let s = 0.5;
  for (let k = 0.5; k < 40; k += 1) {
    e(k);
    const a = k * 0.5, z = a * a - k * 3.5, w = inlinedLoop((k * 7) ^ 5, g);
    h();
    s = s * 0.5 + z * 0.25 - a + w;
  }
  return s;
}
// the last element's value (or callee) is of a kind the loop never saw: its guard fails at or in the inlined call,
// and the branch it takes then reads x
const value = o => o.v, text = o => 's';
function stringValue(n, os) {
  let x = 0, s = 0;
  for (let i = 0; i < n; i++) { x = i * 2 + 1; const r = value(os[i]); if (typeof r === 'string') s += x; x = 0; }
  return s;
}
function stringCallee(n, fs, o) {
  let x = 0, s = 0;
  for (let i = 0; i < n; i++) { x = i * 2 + 1; const g = fs[i], r = g(o); if (typeof r === 'string') s += x; x = 0; }
  return s;
}
function stringSum(n, os) {
  let x = 0, s = 0;
  for (let i = 0; i < n; i++) { x = i * 2 + 1; const r = value(os[i]) + 1; if (typeof r === 'string') s += x; x = 0; }
  return s;
}
for (let k = 0; k < 4000; k++) {
  check('int', int(6, list), '6,51.5');
  check('double', double(6.75, list), '6.75,51.5');
  check('several', several(6, list), '6,7,8,9,51.5');
  check('untouched', untouched(list, k, 2.5, 7), k + ',2.5,7,5,51.5');
  check('catch assigns', catchAssigns(6, list), '6,51.5');
  check('whole loop', wholeLoop(6, 3, list), '18,0.046875,3');
}
for (let k = 0; k < 400; k++) inlinesLoop(sees, other, expect);
const one = { v: 1 }, ones = Array(60).fill(one), same = Array(60).fill(value);
const but = (list, last) => [...list.slice(0, -1), last];
for (let k = 0; k < 400; k++) { stringValue(60, ones); stringCallee(60, same, one); stringSum(60, ones); }
check('string value', stringValue(60, but(ones, { v: 'q' })), 119);
check('string callee', stringCallee(60, but(same, text), one), 119);
check('string sum', stringSum(60, but(ones, { v: 'q' })), 119);
console.log(bad === 0 ? 'ok' : 'FAILED ' + bad);
