// a polymorphic call site (closures of several templates) whose result a jump-if tests right after the call: each
// inlined target's return goes to its own copy of that test, the baseline's call for any other target to the
// test itself. The predicates return compares, `!` of a remainder, ints and tagged values (strings, objects, 0,
// NaN, null, undefined) through `if (p(x))`, `if (!p(x)) continue` and a generator that filters with one, after
// warming up on booleans alone; the result register is also read after its test.
// Every count is checked against one computed from the predicate's definition
let bad = 0;
function check(what, got, want) { if (!Object.is(got, want)) { bad++; if (bad < 20) console.log('FAIL', what, got, want); } }

const N = 2000;

const gt = k => x => x > k;
const div = m => x => !(x % m);
const tag = (v, w) => x => (x % 3 === 0 ? v : w);
const odd = () => x => x & 1;
const neg = () => x => x < 0 ? "no" : 0;

function count(p) {
  let n = 0;
  for (let x = 0; x < N; x++) { if (p(x)) n++; }
  return n;
}
function countNot(p) {
  let n = 0;
  for (let x = 0; x < N; x++) {
    if (!p(x)) continue;
    n++;
  }
  return n;
}
function countKeep(p) {
  let n = 0, t = 0;
  for (let x = 0; x < N; x++) {
    const r = p(x);
    if (r) n++;
    if (r === true) t++;
  }
  return n * 10000 + t;
}
function* filterGen(fn, data) {
  for (const d of data) {
    if (!fn(d)) continue;
    yield d;
  }
}
function* upto(n) { for (let i = 0; i < n; i++) yield i; }
function genSum(p) {
  let s = 0, n = 0;
  for (const d of filterGen(p, upto(N))) { s += d; n++; }
  return s * 4 + n;
}

const countTo = k => (k >= N - 1 ? 0 : N - 1 - Math.max(k, -1));
const multiples = m => Math.floor((N - 1) / m) + 1;
function sumWhere(f) { let s = 0, n = 0; for (let i = 0; i < N; i++) if (f(i)) { s += i; n++; } return s * 4 + n; }

const TRUTHY = ["s", {}, 1, -1, 0.5, [], true];
const FALSY = ["", 0, NaN, null, undefined, false, -0];

function kindOf(r) {
  // the predicate of round r and its expected counts (count, countKeep's true count)
  switch (r % 5) {
    case 0: { const k = (r * 37) % (N + 10) - 5; return [gt(k), countTo(k), countTo(k), x => x > k]; }
    case 1: { const m = (r % 17) + 1; return [div(m), multiples(m), multiples(m), x => x % m === 0]; }
    case 2: {
      const truthy = r >= 200 && (r % 2 === 0);
      const v = truthy ? TRUTHY[r % TRUTHY.length] : (r >= 200 ? FALSY[r % FALSY.length] : true);
      const w = r >= 200 ? FALSY[(r + 3) % FALSY.length] : false;
      const c = v ? Math.floor((N - 1) / 3) + 1 : 0;
      return [tag(v, w), c, v === true ? c : 0, x => x % 3 === 0 && !!v];
    }
    case 3: return [odd(), N / 2, 0, x => (x & 1) === 1];
    default: return [neg(), 0, 0, x => false];
  }
}

for (let r = 0; r < 600; r++) {
  // the first 200 rounds: booleans and ints alone, so the inlined targets' results are not tagged values
  const [p, c, t, f] = kindOf(r < 200 && r % 5 === 4 ? r - 1 : r);
  check(`count ${r}`, count(p), c);
  check(`countNot ${r}`, countNot(p), c);
  check(`countKeep ${r}`, countKeep(p), c * 10000 + t);
  if (r % 3 === 0) check(`genSum ${r}`, genSum(p), sumWhere(f));
}
console.log(bad === 0 ? 'ok' : 'bad ' + bad);
