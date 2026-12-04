// The optimizing tier's ToInt32 of a double (a bitwise operator's operand) at and past 2^63, NaN and the
// infinities, computed in compiled code instead of leaving the loop: each result as 7.1.6 gives it (a BigInt
// reference), for values whose significand shifts by 11 to 31 places and past that
let bad = 0;
function check(what, got, want) { if (!Object.is(got, want)) { bad++; console.log('FAIL', what, got, want); } }

function ref(d) {
  if (!Number.isFinite(d)) return 0;
  return Number(BigInt.asIntN(32, BigInt(Math.trunc(d))));
}

const vals = [2 ** 63, -(2 ** 63), 2 ** 63 + 2 ** 11, 2 ** 64 - 2 ** 11, 2 ** 64, 2 ** 70 + 2 ** 40, -(2 ** 70 + 2 ** 41),
  2 ** 84 + 2 ** 33, 2 ** 84 - 2 ** 32, 2 ** 85, 1e300, -1e300, Number.MAX_VALUE, NaN, Infinity, -Infinity,
  3 * 2 ** 62, 12345.75, -12345.75, 2 ** 31, -(2 ** 31) - 1, 2 ** 53 + 2];
for (let k = 0; k < 64; k++) vals.push((k & 1 ? -1 : 1) * (2 ** (52 + k)) * (1 + k / 64));

// hot loops over doubles (the optimizing tier compiles them)
function orAll(xs, n) {
  let h = 0;
  for (let r = 0; r < n; r++)
    for (let i = 0; i < xs.length; i++) h = (h + (xs[i] * 1 | 0)) | 0;
  return h;
}
function each(xs) {
  const out = [];
  for (let i = 0; i < xs.length; i++) out.push(xs[i] * 1 ^ 0);
  return out;
}
let want = 0;
for (const v of vals) want = (want + ref(v)) | 0;
for (let r = 0; r < 30; r++) check('sum ' + r, orAll(vals, 20), (want * 20) | 0);
for (let r = 0; r < 200; r++) {
  const got = each(vals);
  for (let i = 0; i < vals.length; i++)
    if (got[i] !== ref(vals[i])) { check('value ' + vals[i], got[i], ref(vals[i])); break; }
}
// a double from bytes, as a DataView reads one
{
  const dv = new DataView(new ArrayBuffer(8 * 256));
  for (let i = 0; i < 256 * 8; i++) dv.setUint8(i, (i * 151 + 7) & 255);
  let h = 0, w = 0;
  for (let i = 0; i < 256; i++) w ^= ref(dv.getFloat64(i * 8, true));
  for (let r = 0; r < 50; r++) { h = 0; for (let i = 0; i < 256; i++) h ^= dv.getFloat64(i * 8, true) | 0; }
  check('bytes', h, w);
}

console.log(bad === 0 ? 'ok' : 'FAILED ' + bad);
if (bad) throw new Error('opt-toint32-large: ' + bad + ' failures');
