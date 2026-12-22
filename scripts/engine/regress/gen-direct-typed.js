// a generator's direct step (resumed by a for-of without a frame) has a typed copy: the registers its int adds,
// subtractions and compares read are checked once at the step's entry to hold ints, then used untagged. Each
// generator below runs hot on ints, then on values the copy must leave to the generic step: an add that overflows
// int32, bounds that are doubles (Infinity, 0.5 steps, 2^31), negative ranges, a compare whose boolean is yielded
// (not fused into a jump), subtractions and adds of an immediate past int32, then ints again. Every result is
// checked against a reference computed without generators
let bad = 0;
function check(what, got, want) { if (!Object.is(got, want)) { bad++; if (bad < 20) console.log('FAIL', what, got, want); } }

function* range(lo, hi, step) {
  const s = lo < hi ? (step > 0 ? step : -step) : (step > 0 ? -step : step);
  for (let i = lo; lo < hi ? i <= hi : i >= hi; i += s) yield i;
}
function refRange(lo, hi, step) {
  const s = lo < hi ? (step > 0 ? step : -step) : (step > 0 ? -step : step);
  const out = [];
  for (let i = lo; lo < hi ? i <= hi : i >= hi; i += s) { out.push(i); if (out.length > 5000) break; }
  return out;
}
function sumOf(it, cap) { let s = 0, n = 0; for (const v of it) { s += v; if (++n >= cap) break; } return s + n * 0.5; }
function refSum(a, cap) { let s = 0, n = 0; for (const v of a) { s += v; if (++n >= cap) break; } return s + n * 0.5; }

// a count down by subtraction, and a compare's boolean yielded with the value
function* down(n, k) { while (n > k) { n = n - k; yield n; } }
function refDown(n, k) { const out = []; while (n > k) { n = n - k; out.push(n); } return out; }
function* flags(lo, hi) { for (let i = lo; i < hi; i = i + 1) { const b = i < 17; yield b; yield i > hi - 3; } }
function refFlags(lo, hi) { const out = []; for (let i = lo; i < hi; i = i + 1) { out.push(i < 17); out.push(i > hi - 3); } return out; }
// an immediate add past int32
function* upFrom(i) { while (true) { i = i + 1; yield i; } }
function refUp(i, n) { const out = []; for (let k = 0; k < n; k++) { i = i + 1; out.push(i); } return out; }
function countTrue(it) { let c = 0, n = 0; for (const v of it) { if (v === true) c++; else if (v !== false) c += 1000; n++; } return c * 100000 + n; }
function refCount(a) { let c = 0, n = 0; for (const v of a) { if (v === true) c++; else if (v !== false) c += 1000; n++; } return c * 100000 + n; }

const CASES = [
  [1, 300, 1], [5, 1, 1], [-40, 40, 3], [0, 0, 1],
  [2147483000, 2147483647, 100],          // the add past int32: a double, then the loop ends
  [1, Infinity, 1],                        // a double bound (capped by sumOf)
  [0, 10, 0.5], [0.5, 20, 1], [-2147483648, -2147482000, 7], [2147483648, 2147484000, 9],
];
for (let round = 0; round < 3; round++) {
  for (let rep = 0; rep < 60; rep++) {
    check('ints ' + rep, sumOf(range(1, 400, 1), 1e9), refSum(refRange(1, 400, 1), 1e9));
    check('down ' + rep, sumOf(down(5000, 7), 1e9), refSum(refDown(5000, 7), 1e9));
    check('flags ' + rep, countTrue(flags(0, 60)), refCount(refFlags(0, 60)));
    check('up ' + rep, sumOf(upFrom(rep * 1000), 300), refSum(refUp(rep * 1000, 300), 300));
  }
  for (const [lo, hi, st] of CASES) {
    for (let rep = 0; rep < 8; rep++) {
      check('range ' + lo + ' ' + hi + ' ' + st, sumOf(range(lo, hi, st), 3000), refSum(refRange(lo, hi, st), 3000));
    }
  }
  check('down doubles', sumOf(down(5000.5, 7), 1e9), refSum(refDown(5000.5, 7), 1e9));
  check('down near -2^31', sumOf(down(-2147483000, 100), 50), refSum(refDown(-2147483000, 100), 50));
  check('up past int32', sumOf(upFrom(2147483600), 100), refSum(refUp(2147483600, 100), 100));
  check('up from -2^31', sumOf(upFrom(-2147483649), 100), refSum(refUp(-2147483649, 100), 100));
  check('flags doubles', countTrue(flags(0.5, 40)), refCount(refFlags(0.5, 40)));
}

console.log(bad === 0 ? 'ok' : 'bad ' + bad);
