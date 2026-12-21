// an optimized region compares two ints where they are (a register, a constant, a spill slot): every comparison
// operator, both operand orders, ints held in registers and (with many live at once) in spill slots, constants
// on either side, as a branch and as a value, against the same comparisons on doubles
let bad = 0;
function check(what, got, want) { if (!Object.is(got, want)) { bad++; console.log('FAIL', what, got, want); } }

function cmpCount(xs, ys, n) {
  // many ints live at once, so some of them sit in spill slots
  let lt = 0, le = 0, gt = 0, ge = 0, eq = 0, ne = 0, kl = 0, kg = 0, ke = 0, s1 = 0, s2 = 0, s3 = 0, s4 = 0;
  let v = 0;
  for (let i = 0; i < n; i++) {
    const x = xs[i % xs.length], y = ys[i % ys.length];
    if (x < y) lt++;
    if (x <= y) le++;
    if (x > y) gt++;
    if (x >= y) ge++;
    if (x === y) eq++;
    if (x !== y) ne++;
    if (x < 3) kl++;
    if (5 < y) kg++;
    if (x === -2) ke++;
    s1 += lt & 3; s2 += le & 5; s3 += gt & 7; s4 += ge & 9;
    v += (x < y) + (y >= 3) * 2 + (lt > ge) * 4 + (s1 <= s2) * 8;
  }
  return [lt, le, gt, ge, eq, ne, kl, kg, ke, s1, s2, s3, s4, v].join();
}
// the same on doubles (x + 0.5 against y + 0.5 orders like x against y; the constants moved by 0.5 too)
function cmpCountD(xs, ys, n) {
  let lt = 0, le = 0, gt = 0, ge = 0, eq = 0, ne = 0, kl = 0, kg = 0, ke = 0, s1 = 0, s2 = 0, s3 = 0, s4 = 0;
  let v = 0;
  for (let i = 0; i < n; i++) {
    const x = xs[i % xs.length] + 0.5, y = ys[i % ys.length] + 0.5;
    if (x < y) lt++;
    if (x <= y) le++;
    if (x > y) gt++;
    if (x >= y) ge++;
    if (x === y) eq++;
    if (x !== y) ne++;
    if (x < 3.5) kl++;
    if (5.5 < y) kg++;
    if (x === -1.5) ke++;
    s1 += lt & 3; s2 += le & 5; s3 += gt & 7; s4 += ge & 9;
    v += (x < y) + (y >= 3.5) * 2 + (lt > ge) * 4 + (s1 <= s2) * 8;
  }
  return [lt, le, gt, ge, eq, ne, kl, kg, ke, s1, s2, s3, s4, v].join();
}
const XS = [-2, 0, 3, 7, 7, -5, 2147483647, -2147483648, 4];
const YS = [3, 0, -2, 7, 9, 6, -2147483648, 2147483647];
for (let r = 0; r < 400; r++) {
  const n = 50 + (r & 15);
  const got = cmpCount(XS, YS, n), want = cmpCountD(XS, YS, n);
  if (got !== want) check('counts ' + r, got, want);
}
// a loop bound in a register, a constant and a spilled one
function bounds(n, m) {
  let a = 0, b = 0, c = 0, d = 0, e = 0, f = 0, g = 0, h = 0, i2 = 0, j = 0;
  for (let i = 0; i < n; i++) {
    for (let k = 10; k > m; k--) a++;
    for (let k = 0; 4 >= k; k++) b++;
    c += a & 1; d += b & 1; e += c & 1; f += d & 1; g += e & 1; h += f & 1; i2 += g & 1; j += h & 1;
  }
  return [a, b, c, d, e, f, g, h, i2, j].join();
}
for (let r = 0; r < 300; r++) {
  const m = r % 13;
  const got = bounds(20, m).split(',').map(Number);
  const inner = Math.max(0, 10 - m);
  check('bounds a ' + r, got[0], 20 * inner);
  check('bounds b ' + r, got[1], 20 * 5);
}
console.log(bad === 0 ? 'ok' : 'bad ' + bad);
