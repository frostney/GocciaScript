// int remainders by constant divisors in hot loops: a power-of-two divisor (1, 2, 256, 2^30) takes the dividend's
// low bits, other divisors (3, 6, 1000) divide. Dividends stay non-negative while the loop warms up, then go
// negative (a remainder that keeps its sign, and -0 from an exact multiple), so the optimized region leaves
let bad = 0;
function check(what, got, want) { if (!Object.is(got, want)) { bad++; console.log('FAIL', what, got, want); } }
function rem(a, b) { const r = a - b * Math.trunc(a / b); return r === 0 && a < 0 ? -0 : r; }

function by1(n, off) { let s = 0; for (let i = 0; i < n; i++) s = s + (i + off) % 1; return s; }
function by2(n, off) { let s = 0; for (let i = 0; i < n; i++) s = s + (i + off) % 2; return s; }
function by256(n, off) { let s = 0; for (let i = 0; i < n; i++) s = s + ((i * 37 + off) % 256) * (i & 3); return s; }
function by2p30(n, off) { let s = 0; for (let i = 0; i < n; i++) s = s + (((i * 654321 + off) | 0) % 1073741824 & 1023); return s; }
function by3(n, off) { let s = 0; for (let i = 0; i < n; i++) s = s + (i + off) % 3; return s; }
function by6(n, off) { let s = 0; for (let i = 0; i < n; i++) s = s + (i * 5 + off) % 6; return s; }
function by1000(n, off) { let s = 0; for (let i = 0; i < n; i++) s = s + (i * 7 + off) % 1000; return s; }
// the last remainder itself, so a -0 result is seen
function lastBy4(n, off) { let r = 1; for (let i = 0; i < n; i++) r = (i + off) % 4; return r; }
function lastBy256(n, off) { let r = 1; for (let i = 0; i < n; i++) r = (i * 256 + off) % 256; return r; }

function want(n, off, f) { let s = 0; for (let i = 0; i < n; i++) s = s + f(i, off); return s; }
const CASES = [
  ['by1', by1, (i, o) => rem(i + o, 1)],
  ['by2', by2, (i, o) => rem(i + o, 2)],
  ['by256', by256, (i, o) => rem(i * 37 + o, 256) * (i & 3)],
  ['by2p30', by2p30, (i, o) => rem((i * 654321 + o) | 0, 1073741824) & 1023],
  ['by3', by3, (i, o) => rem(i + o, 3)],
  ['by6', by6, (i, o) => rem(i * 5 + o, 6)],
  ['by1000', by1000, (i, o) => rem(i * 7 + o, 1000)],
];
for (let round = 0; round < 40; round++) {
  for (const [name, f, w] of CASES) check(name + ' warm', f(3000, round), want(3000, round, w));
}
for (const off of [-1, -5, -3000, -2999, -1073741824 - 7]) {
  for (const [name, f, w] of CASES) check(name + ' ' + off, f(3000, off), want(3000, off, w));
}

for (let round = 0; round < 40; round++) {
  check('lastBy4 warm', lastBy4(3000, round), rem(2999 + round, 4));
  check('lastBy256 warm', lastBy256(3000, round), rem(2999 * 256 + round, 256));
}
check('lastBy4 -0', lastBy4(3000, -3003), -0);
check('lastBy4 neg', lastBy4(3000, -3002), -3);
check('lastBy256 -0', lastBy256(3000, -3000 * 256), -0);
check('lastBy256 neg', lastBy256(3000, -3000 * 256 - 3), -3);

console.log(bad === 0 ? 'ok' : 'bad ' + bad);
