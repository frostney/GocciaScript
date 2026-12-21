// a branch on a tagged value's truthiness leaves its answer in the flags (each falsy kind equal, each truthy kind not
// equal), and a jump on a boolean the optimizing tier knows (a folded comparison of two typeof strings, a constant an
// inlined callee returns, an int compared with itself) becomes a plain jump or none. Each loop here is compiled while
// it sees one kind of value (objects first, or ints first: the pointer test comes first or last), then meets every
// kind; every result is checked against a reference computed without the function under test
let bad = 0;
function check(what, got, want) { if (!Object.is(got, want)) { bad++; if (bad < 20) console.log('FAIL', what, got, want); } }

const kinds = [{}, [], 0, 1, -1, 2147483647, -2147483648, '', 'a', 'false', 0.5, -0, NaN, Infinity, -Infinity, 1e-300,
  true, false, undefined, null, () => 0, Symbol('s'), 10n, 0n];
const truthy = (v) => (v ? 1 : 0);
const want = kinds.map(truthy);

// the tagged value's truthiness branched on in a loop (a phi of tagged values: no kind known)
function countTruthy(xs, n) {
  let c = 0;
  for (let i = 0; i < n; i++) { const v = xs[i % xs.length]; if (v) c += 1; else c += 100; }
  return c;
}
function countWant(xs, n) {
  let c = 0;
  for (let i = 0; i < n; i++) c += truthy(xs[i % xs.length]) ? 1 : 100;
  return c;
}
{
  const objs = [{}, [], {}, () => 1];
  const ints = [1, 0, 7, -3, 0];
  for (let r = 0; r < 30; r++) check('objects ' + r, countTruthy(objs, 2000), countWant(objs, 2000));
  for (let r = 0; r < 10; r++) check('all after objects ' + r, countTruthy(kinds, 2000), countWant(kinds, 2000));
}
function countTruthy2(xs, n) {
  let c = 0;
  for (let i = 0; i < n; i++) { const v = xs[i % xs.length]; while (v) { c += 1; break; } if (!v) c += 100; }
  return c;
}
{
  const ints = [1, 0, 7, -3, 0];
  for (let r = 0; r < 30; r++) check('ints ' + r, countTruthy2(ints, 2000), countWant(ints, 2000));
  for (let r = 0; r < 10; r++) check('all after ints ' + r, countTruthy2(kinds, 2000), countWant(kinds, 2000));
}
// a branch whose edges carry a phi's moves (t joins after the if: the jump past it and the fall into it both move a
// value), on undefined, null, false and true first, then on every kind
function joinTruthy(xs, n) {
  let c = 0;
  for (let i = 0; i < n; i++) { const v = xs[i % xs.length]; let t = 100; if (v) t = 1; c += t; }
  return c;
}
{
  const consts = [undefined, null, false, true, undefined, true];
  for (let r = 0; r < 30; r++) check('join consts ' + r, joinTruthy(consts, 2000), countWant(consts, 2000));
  for (let r = 0; r < 10; r++) check('join all ' + r, joinTruthy(kinds, 2000), countWant(kinds, 2000));
}
// each kind on its own, in a loop compiled for it
for (let k = 0; k < kinds.length; k++) {
  const one = [kinds[k]];
  let got;
  try { got = countTruthy(one, 3000); } catch (e) { got = 'throw ' + e; }
  check('kind ' + k, got, want[k] ? 3000 : 300000);
}

// jumps on booleans the tier knows: typeof compares of known kinds, constants returned by inlined callees
function sameType(a, b) { if (typeof a != typeof b) return false; return true; }
function isNum(x) { return typeof x === 'number'; }
function yes() { return true; }
function no() { return false; }
function known(n) {
  let s = 0;
  for (let i = 0; i < n; i++) {
    if (sameType(i, i + 1)) s += 1;
    if (!sameType(i, 'x')) s += 10;
    if (isNum(i)) s += 100;
    if (yes()) s += 1000;
    if (no()) s += 100000;
    if (!no()) s += 10000;
  }
  return s;
}
for (let r = 0; r < 40; r++) check('known ' + r, known(1000), 1000 * 11111);
// the same callees on other kinds afterwards (the folds held only for the kinds they were made for)
function mixed(xs) {
  let s = 0;
  for (let i = 0; i < xs.length; i++) {
    if (sameType(xs[i], 1)) s += 1;
    if (isNum(xs[i])) s += 10;
  }
  return s;
}
{
  const nums = [1, 2.5, -3, 0];
  for (let r = 0; r < 30; r++) check('mixed nums ' + r, mixed(nums), 44);
  const others = ['a', 1, {}, 2, null, 3.5, undefined, true];
  for (let r = 0; r < 10; r++) check('mixed others ' + r, mixed(others), 33);
}

// int identities (x | 0, x ^ 0, x << 0, x >> 0, x & -1 the int itself; x >>> 0 not) and an int compared with itself
// (a double compared with itself is not always equal: NaN), compiled on ints, then given doubles and others
function idents(xs) {
  let s = 0;
  for (let i = 0; i < xs.length; i++) {
    const x = xs[i];
    if ((x | 0) == x) s += 1;
    if ((x ^ 0) === x) s += 2;
    if ((x << 0) == x) s += 4;
    if ((x >> 0) == x) s += 8;
    if ((x & -1) == x) s += 16;
    if ((x >>> 0) == x) s += 32;
    if (x == x) s += 64;
    if (x <= x) s += 128;
    if (x < x) s += 256;
    if (x != x) s += 512;
  }
  return s;
}
function identsWant(xs) {
  let s = 0;
  for (const x of xs) {
    const b = [(x | 0) == x, (x ^ 0) === x, (x << 0) == x, (x >> 0) == x, (x & -1) == x, (x >>> 0) == x, x == x, x <= x,
      x < x, x != x];
    for (let k = 0; k < b.length; k++) if (b[k]) s += 1 << k;
  }
  return s;
}
{
  const ints = [0, 1, -1, 5, -7, 2147483647, -2147483648, 12345];
  const others = [1.5, -0, NaN, 4294967301, -2147483649, Infinity, '7', '1.5', null, undefined, true, -5, 3];
  for (let r = 0; r < 40; r++) check('idents ints ' + r, idents(ints), identsWant(ints));
  for (let r = 0; r < 10; r++) check('idents others ' + r, idents(others), identsWant(others));
}

// an int compared with itself, branched on: the branch always goes the same way
function selfBranch(n) {
  let s = 0;
  for (let i = 0; i < n; i++) {
    const x = i | 0;
    if (x == x) s += 1; else s += 1000;
    if (x != x) s += 100000; else s += 10;
    if (x === x) s += 100;
  }
  return s;
}
for (let r = 0; r < 40; r++) check('self branch ' + r, selfBranch(500), 500 * 111);

// a compare an inlined callee returns, branched on in its caller (the compare's flags across the return)
function eqNum(a, b) { if (typeof a != typeof b) return false; return a == b; }
function ltNum(a, b) { return a < b; }
function findIn(xs, key) {
  let i = 0;
  while (i < xs.length && !eqNum(xs[i], key)) i++;
  let below = 0;
  for (let j = 0; j < xs.length; j++) if (ltNum(xs[j], key)) below++;
  return i * 1000 + below;
}
{
  const xs = [5, 3, 9, 1, 7, 2, 8];
  const wantF = (k) => { let i = xs.indexOf(k); if (i < 0) i = xs.length; return i * 1000 + xs.filter((v) => v < k).length; };
  for (let r = 0; r < 40; r++) for (const k of [5, 1, 8, 4, 10]) check('find ' + r + ' ' + k, findIn(xs, k), wantF(k));
  const ys = [5, 3.5, NaN, '9', 1];
  const wantG = (k) => { let i = 0; while (i < ys.length && !(typeof ys[i] === typeof k && ys[i] == k)) i++;
    return i * 1000 + ys.filter((v) => v < k).length; };
  for (const k of [3.5, 1, NaN, 9, '9']) check('find others ' + k, (() => { const save = xs.slice(); xs.length = 0;
    xs.push(...ys); const g = findIn(xs, k); xs.length = 0; xs.push(...save); return g; })(), wantG(k));
}

console.log(bad === 0 ? 'ok' : 'FAILED ' + bad);
if (bad) throw new Error('opt-branch-flags: ' + bad + ' failures');
