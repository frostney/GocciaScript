// typed array accesses at x and then x + 1 .. x + 7 in one block through the same cached view: the access at x also
// checks x + (the largest k) below the length, and the later ones skip their own check and address from x. Each case
// runs compiled loops over every element kind, at the end of the array (where x + k is out of bounds: stores do
// nothing, reads give undefined), from a negative x, through two views of different lengths, and with an x + k the
// code reads again. Every result is checked against a reference computed with plain arrays
let bad = 0;
function check(what, got, want) { if (!Object.is(got, want)) { bad++; if (bad < 20) console.log('FAIL', what, got, want); } }

const kinds = [Uint8Array, Int8Array, Uint8ClampedArray, Int16Array, Uint16Array, Int32Array, Uint32Array, Float32Array, Float64Array];
// the value a typed array of kind C stores for v (one element written and read back)
function stored(C, v) { const t = new C(1); t[0] = v; return t[0]; }

// stores at i .. i + 3 for i from lo while i < hi, stepping by step; the reference applies the same to a plain
// array, dropping indices outside 0 .. length - 1
function put4(a, lo, hi, step, v) {
  for (let i = lo; i < hi; i += step) { a[i] = v + i; a[i + 1] = v + i * 2; a[i + 2] = v - i; a[i + 3] = v + 1.5; }
}
function put4Ref(C, r, lo, hi, step, v) {
  const set = (k, x) => { if (k >= 0 && k < r.length) r[k] = stored(C, x); };
  for (let i = lo; i < hi; i += step) { set(i, v + i); set(i + 1, v + i * 2); set(i + 2, v - i); set(i + 3, v + 1.5); }
}
// reads at i .. i + 7, summed per pass (undefined out of bounds: NaN)
function get8(a, lo, hi, step) {
  let s = 0;
  for (let i = lo; i < hi; i += step) s += a[i] * 3 + a[i + 1] - a[i + 2] + a[i + 3] * 2 + a[i + 5] - a[i + 7];
  return s;
}
function get8Ref(r, lo, hi, step) {
  const g = (k) => (k >= 0 && k < r.length) ? r[k] : undefined;
  let s = 0;
  for (let i = lo; i < hi; i += step) s += g(i) * 3 + g(i + 1) - g(i + 2) + g(i + 3) * 2 + g(i + 5) - g(i + 7);
  return s;
}

// a copy of put4 and get8 per kind (indirect eval: a template of its own, so each compiles for its one kind)
const copies = new Map();
for (const C of kinds)
  copies.set(C, { put4: (0, eval)('(' + put4.toString() + ')'), get8: (0, eval)('(' + get8.toString() + ')') });

for (let round = 0; round < 6; round++)
  for (const C of kinds) {
    const { put4, get8 } = copies.get(C);
    for (const len of [64, 66, 67]) {
      const a = new C(len), r = new Array(len).fill(0);
      // in bounds, then up to the end (the last group partly out), then from a negative start
      const ranges = [[0, len - 4, 4], [0, len, 4], [1, len, 3], [-2, len - 4, 4], [len - 3, len + 2, 1]];
      for (const [lo, hi, step] of ranges) {
        put4(a, lo, hi, step, 7 + round);
        put4Ref(C, r, lo, hi, step, 7 + round);
        for (let k = 0; k < len; k++) check(C.name + ' put ' + len + ' ' + lo + ' ' + hi + ' ' + k, a[k], r[k]);
        check(C.name + ' get ' + len + ' ' + lo + ' ' + hi, get8(a, lo, hi, step), get8Ref(r, lo, hi, step));
        check(C.name + ' get tail ' + len, get8(a, len - 8, len, 1), get8Ref(r, len - 8, len, 1));
      }
    }
  }

// two views with the same index: the shorter one's x + 1 out of bounds while the longer one's x + 3 is in
function two(a, b, n) {
  let s = 0;
  for (let i = 0; i < n; i++) { s += a[i] + b[i] * 2; s += a[i + 3] * 3 + b[i + 1]; }
  return s;
}
function twoRef(ar, br, n) {
  const g = (r, k) => (k >= 0 && k < r.length) ? r[k] : undefined;
  let s = 0;
  for (let i = 0; i < n; i++) { s += g(ar, i) + g(br, i) * 2; s += g(ar, i + 3) * 3 + g(br, i + 1); }
  return s;
}
{
  const a = new Float64Array(100), b = new Float64Array(40);
  for (let k = 0; k < 100; k++) a[k] = k * 0.5;
  for (let k = 0; k < 40; k++) b[k] = 100 - k;
  const ar = Array.from(a), br = Array.from(b);
  for (let round = 0; round < 200; round++) {
    check('two in ' + round, two(a, b, 39), twoRef(ar, br, 39));
    check('two past ' + round, two(a, b, 40), twoRef(ar, br, 40));
  }
}

// an x + k the code also reads: the add stays
function keep(a, n) {
  let s = 0;
  for (let i = 0; i < n; i += 2) { const j = i + 1; a[i] = i; a[j] = j * 3; s += j; }
  return s;
}
{
  for (let round = 0; round < 200; round++) {
    const a = new Int32Array(50);
    let want = 0;
    for (let i = 0; i < 50; i += 2) want += i + 1;
    check('keep sum ' + round, keep(a, 50), want);
    let ok = true;
    for (let i = 0; i < 50; i += 2) if (a[i] !== i || a[i + 1] !== (i + 1) * 3) ok = false;
    check('keep stores ' + round, ok, true);
  }
}

console.log(bad === 0 ? 'ok' : 'FAILED ' + bad);
if (bad) throw new Error('opt-ta-group: ' + bad + ' failures');
