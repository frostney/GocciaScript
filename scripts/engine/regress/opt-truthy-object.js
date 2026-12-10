// a truthy test of a register that held objects (and undefined or null) when the region compiled takes an object
// as true and undefined or null as false, and leaves the region for anything else; on its true edge the register is
// known to be an object, so property reads and stores there skip the pointer and cell kind checks. Each case runs
// with objects and null first (the code compiled), then with values that are none of those, and on the false edge
// with null and undefined read through an inlined callee or, after the one falsy object filled its cache, directly. Every result is checked against a reference computed
// without the function under test
let bad = 0;
function check(what, got, want) { if (!Object.is(got, want)) { bad++; if (bad < 20) console.log('FAIL', what, got, want); } }

// the true edge reads, the false edge hands the value to an inlined read (which throws for null and undefined)
function readV(o) { return o.v; }
function g(x) { if (x) return x.v + 1; return readV(x); }
function safe(x) { try { return g(x); } catch (e) { return -1; } }
const objs = [];
for (let i = 0; i < 64; i++) objs.push({ v: i, w: 0 });
const others = [5, 'str', true, 2.5, Symbol('s'), 7n, [1, 2], function f() {}];
function value(r, i) {
  if (i % 9 === 0) return i % 2 ? null : undefined;
  if (r >= 20 && i % 13 === 0) return others[i % others.length];
  return objs[i % 64];
}
function want(v) {
  if (v === null || v === undefined) return -1;
  if (typeof v === 'object' && !Array.isArray(v)) return v.v + 1;
  return NaN;
}
for (let r = 0; r < 40; r++)
  for (let i = 0; i < 500; i++) { const v = value(r, i); check('g ' + r + ' ' + i, safe(v), want(v)); }

// the false edge hands null and undefined to an inlined read whose cache objects filled (compiled as a guarded read)
function readW(o) { return o.v; }
for (let i = 0; i < 5000; i++) readW(objs[i % 64]);
function g2(x) { if (x) return 1; return readW(x); }
function safe2(x) { try { return g2(x); } catch (e) { return -1; } }
for (let r = 0; r < 40; r++)
  for (let i = 0; i < 500; i++) { const v = i % 5 === 0 ? (i % 2 ? null : undefined) : objs[i % 64]; check('g2 ' + r + ' ' + i, safe2(v), v ? 1 : -1); }

// a truthy test whose first value that is neither an object nor nullish is an int, then a boolean and a double
function g3(x) { if (x) return x.v + 1; return 0; }
const late = [5, true, 2.5, 'str'];
for (let r = 0; r < 40; r++)
  for (let i = 0; i < 500; i++) {
    const v = i % 7 === 0 ? null : (r >= 20 && i % 11 === 0 ? late[(i / 11 | 0) % late.length] : objs[i % 64]);
    check('g3 ' + r + ' ' + i, g3(v), v === null ? 0 : (typeof v === 'object' ? v.v + 1 : NaN));
  }

// the false edge reads the value itself, its cache filled by the one object that is falsy (IsHTMLDDA, seen before
// the code compiled): null and undefined reaching that read in compiled code must still throw
function g4(x) { if (x) return 1; return x.v + 1; }   // (the + 1: a region worth compiling)
function safe4(x) { try { return g4(x); } catch (e) { return -1; } }
if (typeof GocciaHost !== 'undefined' && 'IsHTMLDDA' in GocciaHost) {   // (IsHTMLDDA itself is falsy)
  const dda = GocciaHost.IsHTMLDDA;
  dda.v = 7;
  for (let i = 0; i < 3; i++) check('g4 dda ' + i, safe4(dda), 8);
  for (let r = 0; r < 40; r++)
    for (let i = 0; i < 500; i++) { const v = i % 5 === 0 ? (i % 2 ? null : undefined) : objs[i % 64]; check('g4 ' + r + ' ' + i, safe4(v), v ? 1 : -1); }
} else check('GocciaHost.IsHTMLDDA present', false, true);

// stores on the true edge (objects only, in a loop), read back without the function under test
function bumpAll(arr) { let n = 0; for (let i = 0; i < arr.length; i++) { const x = arr[i]; if (x) { x.w = x.v + x.w; n++; } } return n; }
const BA = [];
for (let i = 0; i < 500; i++) BA.push(i % 9 === 0 ? null : objs[i % 64]);
let nb = 0;
for (let r = 0; r < 40; r++) nb += bumpAll(BA);
let ws = 0, wantWs = 0, cnt = new Array(64).fill(0);
for (let i = 0; i < 500; i++) if (i % 9 !== 0) cnt[i % 64] += 40;
for (let k = 0; k < 64; k++) { ws += objs[k].w; wantWs += k * cnt[k]; }
check('bump count', nb, cnt.reduce((a, b) => a + b, 0));
check('bump sum', ws, wantWs);

// a list walked while its entry is truthy: ending in null, then in a truthy value that is not an object
function walk(e) { let s = 0, n = 0; while (e) { s += e.v; e = e.next; if (++n > 100) break; } return s * 1000 + n; }
function list(len, tail) { let e = tail; for (let i = len; i > 0; i--) e = { v: i, next: e }; return e; }
for (let r = 0; r < 40; r++) {
  const tail = r < 20 ? null : others[r % others.length];
  const len = 10 + (r % 7);
  const head = list(len, tail);
  let s = len * (len + 1) / 2, n = len;
  if (tail !== null) {
    // the tail is truthy: one more step reads its v (undefined) and its next (undefined)
    s = NaN; n = len + 1;
  }
  for (let k = 0; k < 50; k++) check('walk ' + r + ' ' + k, walk(head), s * 1000 + n);
}

console.log(bad === 0 ? 'ok' : 'FAILED ' + bad);
if (bad) throw new Error('opt-truthy-object: ' + bad + ' failures');
