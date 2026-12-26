// Strings built in concatenation buffers with room at both ends (#3616), checked against a plain model: a seeded run
// of random prepends, appends, wraps, joins, slices and shared copies over eight variables, each string's text kept
// beside it as an array of code units built without concatenating strings. A prepend to the newest front of a buffer
// and an append to its newest end write in place, so every string that shares a buffer with the one written is
// checked again after each step: an in-place write must never change a string another variable holds. The pieces
// are one-byte and two-byte text, short and longer than the strings they meet. Each operation is a small function,
// so that compiled code runs them too (GOCCIA_JIT_HOT=1 compiles them at once). Prints ok last.
let bad = 0;
function check(what, got, want) { if (!Object.is(got, want)) { bad++; if (bad < 20) console.log('FAIL', what, got, want); } }

let seed = 0x2545f491;
function rnd(n) { seed ^= seed << 13; seed ^= seed >>> 17; seed ^= seed << 5; return (seed >>> 0) % n; }

function units(s) { const r = []; for (let i = 0; i < s.length; i++) r.push(s.charCodeAt(i)); return r; }
const pieces = ['a', 'bc', 'xyz0', '\u00e9', '\u0105\u010d', '\u4e2d\u6587', 'q'.repeat(40), '\u03a9'.repeat(300),
  'z'.repeat(700), 'mixed\u00ff\u0100'];
const pieceUnits = pieces.map(units);

// the operations, each the string and its model's
function prepend(p, s) { return p + s; }
function append(s, p) { return s + p; }
function wrap(p, s, q) { return p + s + q; }
function join(s, t) { return s + t; }
function cut(s, a, b) { return s.slice(a, b); }

const N = 8, CAP = 3000, STEPS = 2000;
const vs = [], ms = [];
for (let i = 0; i < N; i++) { const k = rnd(pieces.length); vs.push(pieces[k]); ms.push(pieceUnits[k]); }

function same(i, what) {
  const s = vs[i], m = ms[i];
  if (s.length !== m.length) { check(what + ' length of v' + i, s.length, m.length); return; }
  for (let k = 0; k < m.length; k++) if (s.charCodeAt(k) !== m[k]) { check(what + ' v' + i + ' at ' + k, s.charCodeAt(k), m[k]); return; }
}

for (let step = 0; step < STEPS && bad === 0; step++) {
  const i = rnd(N), j = rnd(N), k = rnd(N), p = rnd(pieces.length), q = rnd(pieces.length);
  const op = rnd(10);
  if (op === 0) { vs[i] = prepend(pieces[p], vs[j]); ms[i] = pieceUnits[p].concat(ms[j]); }
  else if (op === 1) { vs[i] = append(vs[j], pieces[p]); ms[i] = ms[j].concat(pieceUnits[p]); }
  else if (op === 2) { vs[i] = wrap(pieces[p], vs[j], pieces[q]); ms[i] = pieceUnits[p].concat(ms[j], pieceUnits[q]); }
  else if (op === 3) { vs[i] = join(vs[j], vs[k]); ms[i] = ms[j].concat(ms[k]); }
  else if (op === 4) {
    const n = ms[j].length, a = rnd(n + 1), b = a + rnd(n - a + 1);
    vs[i] = cut(vs[j], a, b); ms[i] = ms[j].slice(a, b);
  }
  else if (op === 5) { vs[i] = vs[j]; ms[i] = ms[j]; }
  else if (op === 6) {
    // a run of prepends, one-byte then two-byte halfway
    const n = 1 + rnd(60);
    for (let t = 0; t < n; t++) { const r = t < n / 2 ? 2 : 5; vs[i] = prepend(pieces[r], vs[i]); ms[i] = pieceUnits[r].concat(ms[i]); }
  }
  else if (op === 7) {
    const n = 1 + rnd(60);
    for (let t = 0; t < n; t++) { vs[i] = append(vs[i], pieces[p]); ms[i] = ms[i].concat(pieceUnits[p]); }
  }
  else if (op === 8) {
    const n = 1 + rnd(40);
    for (let t = 0; t < n; t++) { vs[i] = wrap(pieces[p], vs[i], pieces[q]); ms[i] = pieceUnits[p].concat(ms[i], pieceUnits[q]); }
  }
  else {
    // a string kept in another variable, prepended to and appended to from both: each keeps its own text
    vs[k] = vs[j]; ms[k] = ms[j];
    vs[i] = prepend(pieces[p], vs[j]); ms[i] = pieceUnits[p].concat(ms[j]);
    vs[j] = append(vs[j], pieces[q]); ms[j] = ms[j].concat(pieceUnits[q]);
  }
  // keep the strings short enough to check every step
  for (let v = 0; v < N; v++) if (ms[v].length > CAP) { vs[v] = pieces[p]; ms[v] = pieceUnits[p]; }
  same(i, 'step ' + step);
  same(j, 'step ' + step + ' (source)');
  same(k, 'step ' + step + ' (other)');
  if (step % 200 === 199) {
    for (let v = 0; v < N; v++) same(v, 'step ' + step + ' (all)');
    // compares and keys as the same text made flat
    const flat = String.fromCharCode.apply(null, ms[i]);
    check('step ' + step + ' equal', vs[i] === flat, true);
    const o = {}; o[flat] = step;
    check('step ' + step + ' key', o[vs[i]], step);
  }
}
for (let v = 0; v < N; v++) same(v, 'end');
console.log(bad === 0 ? 'ok' : 'bad ' + bad);
