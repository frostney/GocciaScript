// an int remainder whose optimized guard failed once (a zero divisor's NaN, a negative dividend's -0) is computed as
// a double from then on: each hot loop below warms up on positive remainders, meets a NaN, and runs again on
// remainders of every sign, by zero, by -1 and of -2^31, its results checked with Object.is, through `!` and as
// a sum. A polymorphic call site's inlined targets (closures of two templates with their own upvalues) run after
// their dispatch's test of the template, and a class constructor called there still throws.
// Every result is checked against a reference computed without the function under test
let bad = 0;
function check(what, got, want) { if (!Object.is(got, want)) { bad++; if (bad < 20) console.log('FAIL', what, got, want); } }
function rem(a, b) {
  if (b === 0) return NaN;
  const r = a - b * Math.trunc(a / b);
  return r === 0 && (a < 0 || Object.is(a, -0)) ? -0 : r;
}

const XS = [], YS = [];
function fill(kind) {
  XS.length = 0; YS.length = 0;
  for (let i = 0; i < 4000; i++) {
    let x = i * 7 + 3, y = (i % 13) + 1;
    if (kind === 1) { y = i % 5; }                                  // zero divisors: NaN
    if (kind === 2) { x = -x; }                                     // negative dividends: some -0
    if (kind === 3) { y = -y; }                                     // negative divisors
    if (kind === 4) { x = 0 - (i % 9) * 6; y = (i % 3) + 1; }          // exact negative multiples: -0
    if (kind === 5) { x = i % 2 ? -2147483648 : -(i + 1); y = i % 3 ? -1 : 1; }   // -2^31 and -1
    if (kind === 6) { x = i % 2 ? 0 : 0 - i; y = 0; }                 // 0 % 0, -n % 0
    XS.push(x); YS.push(y);
  }
}
function refLast(kind) { fill(kind); return rem(XS[3999], YS[3999]); }
function refSum(kind) { fill(kind); let s = 0; for (let i = 0; i < 4000; i++) s += rem(XS[i], YS[i]); return s; }
function refNots(kind) { fill(kind); let c = 0; for (let i = 0; i < 4000; i++) if (!rem(XS[i], YS[i])) c++; return c; }
function refNegZeros(kind) { fill(kind); let c = 0; for (let i = 0; i < 4000; i++) if (Object.is(rem(XS[i], YS[i]), -0)) c++; return c; }

function last(xs, ys) { let r = 1; for (let i = 0; i < xs.length; i++) r = xs[i] % ys[i]; return r; }
function sum(xs, ys) { let s = 0; for (let i = 0; i < xs.length; i++) s += xs[i] % ys[i]; return s; }
function nots(xs, ys) { let c = 0; for (let i = 0; i < xs.length; i++) if (!(xs[i] % ys[i])) c++; return c; }
function negZeros(xs, ys) { let c = 0; for (let i = 0; i < xs.length; i++) if (Object.is(xs[i] % ys[i], -0)) c++; return c; }

const ORDER = [0, 0, 0, 1, 0, 2, 3, 4, 5, 6, 0, 1, 2, 3, 4, 5, 6];
const WANT = [];
for (let k = 0; k <= 6; k++) WANT.push([refLast(k), refSum(k), refNots(k), refNegZeros(k)]);
for (let round = 0; round < 3; round++) {
  for (const k of ORDER) {
    for (let rep = 0; rep < 12; rep++) {
      fill(k);
      check('last ' + k, last(XS, YS), WANT[k][0]);
      check('sum ' + k, sum(XS, YS), WANT[k][1]);
      check('nots ' + k, nots(XS, YS), WANT[k][2]);
      check('negZeros ' + k, negZeros(XS, YS), WANT[k][3]);
    }
  }
}

// a closure's remainder by its own upvalue (as lazy-collections' factors): n % x for x from n down to 0
function divides(n) { return x => !(n % x); }
function countDivisors(n) { const f = divides(n); let c = 0; for (let x = n; x >= 0; x--) if (f(x)) c++; return c; }
function refDivisors(n) { let c = 0; for (let x = n; x >= 0; x--) if (!rem(n, x)) c++; return c; }
for (let round = 0; round < 200; round++) {
  const n = round % 50;
  check('divisors ' + n, countDivisors(n), refDivisors(n));
}

// a polymorphic call site: a callee argument that was closures of two templates (each with its own upvalue), so
// its compiled loop inlines each behind its dispatch's test of the template; then a class constructor there, which
// called without new still throws
function adder(k) { return x => x + k; }
function scaler(k) { return x => x * k; }
function runner(f, n) { let s = 0; for (let i = 0; i < n; i++) s += f(i); return s; }
function refRun(kind, k, n) { let s = 0; for (let i = 0; i < n; i++) s += kind === 0 ? i + k : i * k; return s; }
class Boxed { constructor(x) { this.x = x; } }
const PLAN = [[0, 1, 40], [1, 3, 40], [0, 7, 20], [1, -2, 20], [2, 0, 20], [0, 2, 20], [1, 5, 20], [2, 0, 20], [0, 9, 10]];
for (const [kind, k, reps] of PLAN) {
  for (let r = 0; r < reps; r++) {
    if (kind === 2) {
      let threw = false;
      try { runner(Boxed, 3000); } catch (e) { threw = e instanceof TypeError; }
      check('class constructor throws', threw, true);
    } else {
      const f = kind === 0 ? adder(k) : scaler(k);
      check('runner ' + kind + ' ' + k, runner(f, 3000), refRun(kind, k, 3000));
    }
  }
}

console.log(bad === 0 ? 'ok' : 'bad ' + bad);
