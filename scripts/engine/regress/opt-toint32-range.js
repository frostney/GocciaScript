// ToInt32 of a double in an optimized loop: cvttsd2si's 64-bit truncation, whose low 32 bits are the answer while
// the double's magnitude is below 2^63; at or past it (and for NaN and the infinities) the instruction gives one
// value, 2^63's bit pattern, and the guard's exit has the interpreter answer
let bad = 0;
function check(what, got, want) { if (!Object.is(got, want)) { bad++; console.log('FAIL', what, got, want); } }

function truncAll(xs, scale) {
  let s = 0;
  for (let i = 0; i < xs.length; i++) s = (s + ((xs[i] * scale) | 0)) | 0;
  return s;
}
function truncOne(x, scale) {
  let s = 0;
  for (let i = 0; i < 2000; i++) s = (s + ((x * scale) | 0)) | 0;
  return s;
}

const plain = new Float64Array(512).map((_, i) => [0.5, 1.5, -2.5, 3.75, 1e9 + 0.5, -1e9 - 0.5, 4294967296.5, 123456.789][i & 7] * (1 + (i >> 3)));
const want = {
  plain: [256797832, 513595794],
  edge: [0, 0, -2048000, 2048000, -318767104, 318767104, 0, 0, 0, 0, 0, -2000, 4000],
  edgeSum: 1,
};
for (let r = 0; r < 60; r++) check('plain ' + r, truncAll(plain, 1 + (r & 1)), want.plain[r & 1]);
// past the warm-up: each value through the hot loop's guard
const edge = [2 ** 63, -(2 ** 63), 2 ** 63 - 1024, -(2 ** 63) + 1024, 1e20, -1e20, 2 ** 64 + 2 ** 32 * 3, NaN, Infinity,
  -Infinity, 2 ** 31, -(2 ** 31) - 1, 2 ** 53 + 2];
for (let k = 0; k < edge.length; k++) check('edge ' + k, truncOne(edge[k], 1), want.edge[k]);
check('edges in the loop', truncAll(new Float64Array(edge), 1), want.edgeSum);
console.log(bad === 0 ? 'ok' : 'FAILED ' + bad);
