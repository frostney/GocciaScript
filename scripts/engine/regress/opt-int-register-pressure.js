// an optimized loop with more live integers than registers: with no embedded instruction its region also allocates
// r14 (which only the baseline's instruction code reads, as the template's inline caches), and a region with one
// (a call it does not inline) leaves r14 to that code; an exit mid-loop writes every value back to the frame
let bad = 0;
function check(what, got, want) { if (!Object.is(got, want)) { bad++; console.log('FAIL', what, got, want); } }

// eleven accumulators live across the loop, each read and written every iteration, plus the bounds and an index
function pressure(n, ta, shift) {
  let a = 1, b = 2, c = 3, d = 4, e = 5, f = 6, g = 7, h = 8, i = 9, j = 10, k = 11;
  for (let x = 0; x < n; x++) {
    const v = ta[x & 7] + shift;
    a = (a + v) | 0; b = (b ^ a) | 0; c = (c + b) | 0; d = (d ^ c) | 0; e = (e + d) | 0; f = (f ^ e) | 0;
    g = (g + f) | 0; h = (h ^ g) | 0; i = (i + h) | 0; j = (j ^ i) | 0; k = (k + j) | 0;
  }
  return (a ^ (b << 1) ^ (c << 2) ^ (d << 3) ^ (e << 4) ^ (f << 5) ^ (g << 6) ^ (h << 7) ^ (i << 8) ^ (j << 9) ^
    (k << 10)) | 0;
}

// the same with a call the region does not inline (it has a try: an embedded call), so it keeps r14 for its code
function opaque(v) { try { return v + 1; } catch (err) { return 0; } }
function pressureCall(n, ta, shift) {
  let a = 1, b = 2, c = 3, d = 4, e = 5, f = 6, g = 7, h = 8, i = 9, j = 10, k = 11;
  for (let x = 0; x < n; x++) {
    const v = opaque(ta[x & 7]) + shift;
    a = (a + v) | 0; b = (b ^ a) | 0; c = (c + b) | 0; d = (d ^ c) | 0; e = (e + d) | 0; f = (f ^ e) | 0;
    g = (g + f) | 0; h = (h ^ g) | 0; i = (i + h) | 0; j = (j ^ i) | 0; k = (k + j) | 0;
  }
  return (a ^ (b << 1) ^ (c << 2) ^ (d << 3) ^ (e << 4) ^ (f << 5) ^ (g << 6) ^ (h << 7) ^ (i << 8) ^ (j << 9) ^
    (k << 10)) | 0;
}

const ta = new Int32Array([3, 1, 4, 1, 5, 9, 2, 6]);
const want = {
  pressure: [-1578433368, -41920264, 752197680, 1532195040],
  call: [-41920264, 752197680, 1532195040, 184446584],
  half: -1578433368, halfCall: -41920264, short: 1498354166,
};
for (let r = 0; r < 40; r++) {
  check('pressure ' + r, pressure(500, ta, r & 3), want.pressure[r & 3]);
  check('pressure with a call ' + r, pressureCall(500, ta, r & 3), want.call[r & 3]);
}
// a double where the loop has only seen ints: the exit in the middle of the loop, then the interpreter goes on
// with the frame's values
check('exit mid-loop', pressure(500, ta, 0.5), want.half);
check('exit mid-loop with a call', pressureCall(500, ta, 0.5), want.halfCall);
// an element read past the view's length (undefined): the exit at its bounds check
check('exit at a bounds check', pressure(500, new Int32Array([7, 7, 7]), 1), want.short);
console.log(bad === 0 ? 'ok' : 'FAILED ' + bad);
