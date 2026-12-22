// an optimized region runs ** as the baseline's code in place (it no longer ends the region): numbers, the
// special values, objects with valueOf, BigInts, a BigInt with a number (a TypeError thrown inside the region and
// caught by its caller), in the function's own loop and in an inlined callee (a static method); each warmed up on numbers first
let bad = 0;
function check(what, got, want) { if (!Object.is(got, want)) { bad++; console.log('FAIL', what, got, want); } }

function powLoop(bs, es, n) {
  let s = 0, last;
  for (let i = 0; i < n; i++) {
    last = bs[i % bs.length] ** es[i % es.length];
    if (typeof last === 'number' && last === last) s += last;
  }
  return [s, last];
}
class M { static sq(x) { return x ** 2; } }
function callee(xs, n) {
  let s = 0;
  for (let i = 0; i < n; i++) s += M.sq(xs[i % xs.length]) + 0.5 ** 1;
  return s;
}
for (let r = 0; r < 300; r++) {
  const [s] = powLoop([2, 3], [2, 3], 40);
  check('warm ' + r, s, 20 * (4 + 27));
  check('warm callee ' + r, callee([1, 2, 3], 30), 10 * (1 + 4 + 9) + 15);
}
check('doubles', powLoop([1.5], [2], 3)[0], 6.75);
check('1 ** Infinity', powLoop([1], [Infinity], 1)[1], NaN);
check('0 ** -1', powLoop([0], [-1], 1)[1], Infinity);
check('-0 ** -1', powLoop([-0], [-1], 1)[1], -Infinity);
check('-8 ** (1/3)', powLoop([-8], [1 / 3], 1)[1], NaN);
check('NaN ** 0', powLoop([NaN], [0], 1)[1], 1);
check('valueOf', powLoop([{ valueOf() { return 3; } }], [{ valueOf() { return 2; } }], 2)[0], 18);
check('strings', powLoop(['2'], ['5'], 1)[1], 32);
check('bigint', powLoop([2n], [10n], 1)[1], 1024n);
let threw = '';
try { powLoop([2n], [3], 1); } catch (e) { threw = e.constructor.name; }
check('bigint with number', threw, 'TypeError');
check('negative bigint exponent', (() => { try { powLoop([2n], [-1n], 1); } catch (e) { return e.constructor.name; } })(), 'RangeError');
check('callee valueOf', callee([{ valueOf() { return 4; } }], 2), 2 * 16 + 1);
check('callee bigint', (() => { try { return callee([3n], 1); } catch (e) { return e.constructor.name; } })(), 'TypeError');
check('after', powLoop([2, 3], [2, 3], 4)[0], 2 * (4 + 27));
console.log(bad === 0 ? 'ok' : 'bad ' + bad);
