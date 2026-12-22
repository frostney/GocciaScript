// a generator template whose loop region first meets a frame whose callee the optimizing tier cannot inline (its
// first estimate fails there) and later frames whose callees it can: the region compiles on a later attempt, and
// every closure of the template, inlinable callee or not, must still give the same results. Also Math.max and
// Math.min of two arguments (ints, doubles, signed zeros, NaN, infinities, non-numbers) checked against a
// reference, from cold code and from a hot loop
let bad = 0;
function check(what, got, want) { if (!Object.is(got, want)) { bad++; if (bad < 20) console.log('FAIL', what, got, want); } }

function* range(lo, hi) { for (let i = lo; i <= hi; i++) yield i; }
function filterLike(fn) {
  return function* (data) {
    let i = 0;
    for (const x of data) {
      if (!fn(x, i++)) continue;
      yield x;
    }
  };
}
// a callee the tier does not inline: it iterates a generator of its own
function slowPrime(n) {
  if (n < 2) return false;
  for (const d of range(2, n - 1)) if (n % d === 0) return false;
  return true;
}
function sumOf(it) { let s = 0; for (const x of it) s += x; return s; }
function refFactors(n) { let s = 0; for (let x = 1; x <= n; x++) if (n % x === 0) s += x; return s; }
function refPrimes(hi) { let s = 0; for (let x = 0; x <= hi; x++) if (slowPrime(x)) s += x; return s; }

// the non-inlinable callee first, long enough for the loop's count-down to run out on its frame
check('primes 0..3000', sumOf(filterLike(slowPrime)(range(0, 3000))), refPrimes(3000));
// then inlinable callees, a new closure for each n
let got = 0, want = 0;
for (let n = 1; n <= 1500; n++) {
  got += sumOf(filterLike(x => !(n % x))(range(1, n)));
  want += refFactors(n);
}
check('factors 1..1500', got, want);
// both kinds interleaved, and a third callee (a different template) through the same generator template
got = 0; want = 0;
for (let n = 1; n <= 600; n++) {
  got += sumOf(filterLike(x => !(n % x))(range(1, n)));
  want += refFactors(n);
  if (n % 50 === 0) {
    got += sumOf(filterLike(slowPrime)(range(n, n + 200)));
    for (let x = n; x <= n + 200; x++) if (slowPrime(x)) want += x;
    got += sumOf(filterLike((x, i) => (x + i) % 7 === 0)(range(0, n)));
    for (let x = 0, i = 0; x <= n; x++, i++) if ((x + i) % 7 === 0) want += x;
  }
}
check('mixed', got, want);

// Math.max / Math.min of two arguments
const vals = [0, -0, 1, -1, 7, 2147483647, -2147483648, 0.5, -0.5, 1e300, -1e300, Infinity, -Infinity, NaN,
  Number.MAX_SAFE_INTEGER, Number.MIN_SAFE_INTEGER, 3.0000001, 2 ** 31, -(2 ** 31) - 1];
function refMax(a, b) {
  if (a !== a || b !== b) return NaN;
  if (a === 0 && b === 0) return (Object.is(a, -0) && Object.is(b, -0)) ? -0 : 0;
  return a > b ? a : b;
}
function refMin(a, b) {
  if (a !== a || b !== b) return NaN;
  if (a === 0 && b === 0) return (Object.is(a, 0) && Object.is(b, 0)) ? 0 : -0;
  return a < b ? a : b;
}
for (const a of vals) for (const b of vals) {
  check(`max(${a}, ${b})`, Math.max(a, b), refMax(a, b));
  check(`min(${a}, ${b})`, Math.min(a, b), refMin(a, b));
}
function hot(a, b) { return Math.max(a, b) - Math.min(a, b); }
for (let r = 0; r < 300; r++)
  for (const a of vals) for (const b of vals) {
    const w = refMax(a, b) - refMin(a, b);
    const g = hot(a, b);
    if (!Object.is(g, w)) check(`hot(${a}, ${b})`, g, w);
  }
// a function made of Math.max and Math.min with default parameters (an optimized function-entry region of two
// inline Math calls), cold and then hot, with every argument kind mixed in once it is optimized
function clamp(input, min = Number.MIN_SAFE_INTEGER, max = Number.MAX_SAFE_INTEGER) {
  return Math.min(max, Math.max(min, input));
}
function refClamp(input, min = Number.MIN_SAFE_INTEGER, max = Number.MAX_SAFE_INTEGER) {
  return refMin(max, refMax(min, input));
}
for (let r = 0; r < 4000; r++) {
  const x = r - 2000;
  check(`clamp(${x})`, clamp(x), refClamp(x));
  check(`clamp(${x}, -5, 5)`, clamp(x, -5, 5), refClamp(x, -5, 5));
  if (r % 97 === 0) for (const a of vals) {
    check(`clamp(${a})`, clamp(a), refClamp(a));
    check(`clamp(${a}, 0, 1)`, clamp(a, 0, 1), refClamp(a, 0, 1));
    check(`clamp(1, ${a})`, clamp(1, a), refClamp(1, a));
    check(`clamp(-0, ${a}, -0)`, clamp(-0, a, -0), refClamp(-0, a, -0));
  }
}
check('clamp("7", "1", "5")', clamp('7', '1', '5'), 5);
check('clamp(undefined)', clamp(undefined), NaN);
check('clamp int result', clamp(3.0), 3);
// non-numbers: converted, in order
const order = [];
const o1 = { valueOf() { order.push(1); return 5; } };
const o2 = { valueOf() { order.push(2); return -3; } };
check('max(obj, obj)', Math.max(o1, o2), 5);
check('min(obj, obj)', Math.min(o1, o2), -3);
check('valueOf order', order.join(), '1,2,1,2');
check('max(1, "5")', Math.max(1, '5'), 5);
check('min("2", 1)', Math.min('2', 1), 1);
check('max(1, undefined)', Math.max(1, undefined), NaN);
check('min(null, 1)', Math.min(null, 1), 0);
check('max(-0, "0")', Object.is(Math.max(-0, '0'), 0), true);
check('max()', Math.max(), -Infinity);
check('min(3)', Math.min(3), 3);
check('max(1, 2, 3)', Math.max(1, 2, 3), 3);
check('min(1, -0, 0)', Math.min(1, -0, 0), -0);

console.log(bad === 0 ? 'ok' : 'bad ' + bad);
