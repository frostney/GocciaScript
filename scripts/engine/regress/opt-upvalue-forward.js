// an optimized closure reads a captured variable straight after its own write to it, while nothing in between can
// run other code; a call, a getter, a valueOf or a write by another closure in between, or a join of two paths,
// still reads the variable itself. Bitwise operations with double constants (0xffffffff, 2 ** 32, 1e20, NaN)
// fold to the constant's ToInt32 (truncated, not rounded)
let bad = 0;
function check(what, got, want) { if (!Object.is(got, want)) { bad++; console.log('FAIL', what, got, want); } }

// a 32-bit integer hash on a captured seed, against the same on a local
const hashC = (function () {
  let seed = 49734321;
  return function () {
    seed = ((seed + 0x7ed55d16) + (seed << 12)) & 0xffffffff;
    seed = ((seed ^ 0xc761c23c) ^ (seed >>> 19)) & 0xffffffff;
    seed = ((seed + 0x165667b1) + (seed << 5)) & 0xffffffff;
    seed = ((seed + 0xd3a2646c) ^ (seed << 9)) & 0xffffffff;
    seed = ((seed + 0xfd7046c5) + (seed << 3)) & 0xffffffff;
    seed = ((seed ^ 0xb55a4f09) ^ (seed >>> 16)) & 0xffffffff;
    return seed & 0xfffffff;
  };
})();
function hashL(n) {
  let seed = 49734321, sum = 0;
  for (let i = 0; i < n; i++) {
    seed = ((seed + 0x7ed55d16) + (seed << 12)) & 0xffffffff;
    seed = ((seed ^ 0xc761c23c) ^ (seed >>> 19)) & 0xffffffff;
    seed = ((seed + 0x165667b1) + (seed << 5)) & 0xffffffff;
    seed = ((seed + 0xd3a2646c) ^ (seed << 9)) & 0xffffffff;
    seed = ((seed + 0xfd7046c5) + (seed << 3)) & 0xffffffff;
    seed = ((seed ^ 0xb55a4f09) ^ (seed >>> 16)) & 0xffffffff;
    sum = (sum + (seed & 0xfffffff)) % 1000000007;
  }
  return sum;
}
{
  let sum = 0;
  for (let i = 0; i < 30000; i++) sum = (sum + hashC()) % 1000000007;
  check('hash', sum, hashL(30000));
}

// each closure below mixes its variable enough to be worth optimizing, then something that writes the variable
// runs, then the closure mixes it again: mix(E) where E is what that something left in it
function mix(v) { v = (v * 7 + 3) & 0xffff; v = (v ^ (v << 5)) & 0xffff; return (v + (v >>> 3)) & 0xffff; }

// another closure on the same variable, called between the write and the read
const shared = (function () {
  let v = 0;
  function bump() { v = v + 100; }
  return function (i) {
    v = (i * 7 + 3) & 0xffff; v = (v ^ (v << 5)) & 0xffff; v = (v + (v >>> 3)) & 0xffff;
    bump();
    v = (v * 7 + 3) & 0xffff; v = (v ^ (v << 5)) & 0xffff; v = (v + (v >>> 3)) & 0xffff;
    return v;
  };
})();

// a getter that writes the variable, read between the write and the read
const viaGetter = (function () {
  let v = 0;
  const o = { get g() { v = 77; return 1; } };
  return function (i) {
    v = (i * 7 + 3) & 0xffff; v = (v ^ (v << 5)) & 0xffff; v = (v + (v >>> 3)) & 0xffff;
    const t = o.g;
    v = (v * 7 + 3) & 0xffff; v = (v ^ (v << 5)) & 0xffff; v = (v + (v >>> 3)) & 0xffff;
    return v + t;
  };
})();

// a valueOf that writes the variable, run by an addition between the write and the read (now and then: the
// addition's operand is a number or that object)
function makeValueOf() {
  let v = 0;
  const w = { valueOf() { v = 1000; return 3; } };
  const f = function (i, x) {
    v = (i * 7 + 3) & 0xffff; v = (v ^ (v << 5)) & 0xffff; v = (v + (v >>> 3)) & 0xffff;
    const t = x + 1;
    v = (v * 7 + 3) & 0xffff; v = (v ^ (v << 5)) & 0xffff; v = (v + (v >>> 3)) & 0xffff;
    return v + t;
  };
  return [f, w];
}
const [viaValueOf, W] = makeValueOf();

// a write on one path only: the read after the join takes either
const viaJoin = (function () {
  let v = 5;
  return function (i) { if (i & 1) v = i; return v; };
})();

// bitwise operations with double constants
function consts(x) {
  return [x & 0xffffffff, x ^ 0xc761c23c, x | 4294967296, x & 1e20, x | NaN, x & -2147483649, x >>> 0xffffffff,
    x << 4294967297, (x & 0xfffffffff) | 0, x | Infinity, x ^ -Infinity, x | 3.7, x & 4294967295.5, x ^ -2.7].join();
}
function constsRef(x) {
  const toI = (d) => { if (d !== d || !isFinite(d)) return 0; d = Math.trunc(d) % 4294967296; if (d < 0) d += 4294967296; return d >= 2147483648 ? d - 4294967296 : d; };
  return [x & toI(0xffffffff), x ^ toI(0xc761c23c), x | toI(4294967296), x & toI(1e20), x | 0, x & toI(-2147483649),
    x >>> (toI(0xffffffff) & 31), x << (toI(4294967297) & 31), (x & toI(0xfffffffff)) | 0, x | 0, x ^ 0, x | 3, x & -1,
    x ^ -2].join();
}

const vals = [0, 1, -1, 12345, -98765, 2147483647, -2147483648, 0x55aa55aa | 0];
let last = 5;
for (let r = 0; r < 20000; r++) {
  const i = (r * 7) & 1023;
  check('shared ' + r, shared(i), mix(mix(i) + 100));
  check('getter ' + r, viaGetter(i), mix(77) + 1);
  const useW = (r & 63) === 63;
  check('valueOf ' + r, viaValueOf(i, useW ? W : 2), useW ? mix(1000) + 4 : mix(mix(i)) + 3);
  if (i & 1) last = i;
  check('join ' + r, viaJoin(i), last);
  const v = vals[r & 7];
  if ((r & 15) === 0) check('consts ' + v, consts(v), constsRef(v));
  else consts(v);
}
// the valueOf that writes the variable first met after the region is hot (on numbers alone)
{
  const [f, w] = makeValueOf();
  for (let r = 0; r < 20000; r++) check('valueOf num ' + r, f(r & 1023, 2), mix(mix(r & 1023)) + 3);
  check('valueOf obj', f(5, w), mix(1000) + 4);
}
console.log(bad === 0 ? 'ok' : 'bad ' + bad);
