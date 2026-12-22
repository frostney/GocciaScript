// typeof in an inlined callee whose code has no string of the result (the optimizing tier stores the atom itself)
// when the operand's kind is known there: ints, doubles and booleans; operands of unknown kind (array elements
// of mixed kinds, properties) keep the baseline's typeof; a loop whose operand changes kind after it was
// optimized; the equality helper shape hash tables use, whose typeof results meet in != and switch; and a
// register that held an object of a known shape and then the atom (its property read checks the receiver again)
let bad = 0;
function check(what, got, want) { if (!Object.is(got, want)) { bad++; console.log('FAIL', what, got, want); } }

function kind(x) { return typeof x; }
function same(a, b) { return typeof a == typeof b; }
function eq(a, b) {
  if (typeof a != typeof b) return false;
  switch (typeof a) { case 'object': return a === b; default: return a == b; }
}

function ints(n) { let c = 0; for (let i = 0; i < n; i++) if (kind(i) === 'number') c++; return c; }
function dbls(n) { let c = 0; for (let i = 0; i < n; i++) if (kind(i * 0.5) === 'number') c++; return c; }
function bools(n) { let c = 0; for (let i = 0; i < n; i++) if (kind(i > 7) === 'boolean') c++; return c; }
function boolLen(n) { let c = 0; for (let i = 0; i < n; i++) c += kind(i > 7).length; return c; }
function lastKinds(n) { let s = ''; for (let i = 0; i < n; i++) s = kind(i) + kind(i * 0.5) + kind(i > 3); return s; }
function mixedSame(n) { let c = 0; for (let i = 0; i < n; i++) if (same(i, i > 3)) c++; return c; }
function elems(a) { let s = ''; for (let i = 0; i < a.length; i++) s = kind(a[i]); return s; }
function elemCount(a) { let c = 0; for (let i = 0; i < a.length; i++) if (kind(a[i]) === 'number') c++; return c; }
function props(objs) { let c = 0; for (let i = 0; i < objs.length; i++) if (kind(objs[i].v) === 'string') c++; return c; }
function eqs(n, k) { let c = 0; for (let i = 0; i < n; i++) { if (eq(i, k)) c++; if (eq(i, i)) c += 2; if (eq(i > 1, true)) c += 4; } return c; }
function changes(n) {
  let x = 0, s = '';
  for (let i = 0; i < n; i++) {
    if (i === n - 4) x = 'str'; else if (i === n - 3) x = null; else if (i === n - 2) x = true; else if (i === n - 1) x = 1.5;
    s += kind(x)[0];
    if (typeof x === 'number' && i < n - 4) x++;
  }
  return s.slice(-6);
}
function reuse(o, n) {
  let r = o;
  const s = r.x;
  if (n & 1) r = typeof n;
  const v = r.x;
  return s + (v === undefined ? 10 : v);
}
function reused(n, o) { let s = 0; for (let i = 0; i < n; i++) s += reuse(o, i); return s; }
const reuseObj = { x: 1, y: 2 };
const nums = []; for (let i = 0; i < 2000; i++) nums.push(i);
const mixed = nums.slice(); mixed[1500] = 'x'; mixed[1600] = true; mixed[1700] = {}; mixed[1800] = undefined; mixed[1999] = 'end';
const objs = []; for (let i = 0; i < 2000; i++) objs.push({ v: i % 5 === 0 ? 's' + i : i });
const cases = [
  ['ints', () => ints(2000)], ['dbls', () => dbls(2000)], ['bools', () => bools(2000)],
  ['mixedSame', () => mixedSame(2000)], ['boolLen', () => boolLen(2000)], ['lastKinds', () => lastKinds(2000)], ['elems', () => elems(mixed)], ['elemCount', () => elemCount(mixed)],
  ['props', () => props(objs)], ['eqs int', () => eqs(2000, 17)], ['eqs str', () => eqs(2000, '17')],
  ['changes', () => changes(2000)], ['reused', () => reused(2000, reuseObj)],
];
const want = { ints: 2000, dbls: 2000, bools: 2000, mixedSame: 0, boolLen: 14000, lastKinds: 'numbernumberboolean',
  elems: 'string', elemCount: 1995, props: 400, 'eqs int': 11993, 'eqs str': 11992, changes: 'nnsobn',
  reused: 1000 * 2 + 1000 * 11 };
for (let r = 0; r < 20; r++) for (const [name, f] of cases) check(name + ' ' + r, f(), want[name]);
console.log(bad === 0 ? 'ok' : 'FAILED ' + bad);
