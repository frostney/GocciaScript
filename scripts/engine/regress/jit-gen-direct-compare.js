// a generator's direct step (a step of moves, arithmetic, compares and jumps from one yield to the next) jumps on a
// compare's own flags where only a jump-if reads its boolean, and makes the boolean where code after the jump
// reads it: each of < <= > >= under if and if-not, on ints (less, equal, greater) and doubles (NaN on either side)
let bad = 0;
function check(what, got, want) { if (!Object.is(got, want)) { bad++; console.log('FAIL', what, got, want); } }

function* lt(a, b, n) { for (let i = 0; i < n; i++) { if (a + i < b) yield 1; else yield 2; } }
function* le(a, b, n) { for (let i = 0; i < n; i++) { if (a + i <= b) yield 1; else yield 2; } }
function* gt(a, b, n) { for (let i = 0; i < n; i++) { if (a + i > b) yield 1; else yield 2; } }
function* ge(a, b, n) { for (let i = 0; i < n; i++) { if (a + i >= b) yield 1; else yield 2; } }
function* notLt(a, b, n) { for (let i = 0; i < n; i++) { if (!(a + i < b)) yield 1; else yield 2; } }
function* notLe(a, b, n) { for (let i = 0; i < n; i++) { if (!(a + i <= b)) yield 1; else yield 2; } }
function* notGt(a, b, n) { for (let i = 0; i < n; i++) { if (!(a + i > b)) yield 1; else yield 2; } }
function* notGe(a, b, n) { for (let i = 0; i < n; i++) { if (!(a + i >= b)) yield 1; else yield 2; } }
// the boolean read after the jump: it must still be made
function* liveLe(a, b, n) { let s = 0; for (let i = 0; i < n; i++) { const c = a + i <= b; if (c) s = s + 1; yield c; } }
function* liveGt(a, b, n) { let s = 0; for (let i = 0; i < n; i++) { const c = a + i > b; if (c) s = s + 1; yield c; } }

// range's loop: the compare's boolean reaches its jump through a jump (a conditional expression's two arms)
function* rng(lo, hi, st) { for (let i = lo; lo < hi ? i <= hi : i >= hi; i += st) yield i; }
function rngWant(lo, hi, st) { const r = []; for (let i = lo; lo < hi ? i <= hi : i >= hi; i += st) r.push(i); return r; }

const REF = {
  lt: (x, b) => x < b, le: (x, b) => x <= b, gt: (x, b) => x > b, ge: (x, b) => x >= b,
};
function sum(g, a, b, n) { let s = 0; let k = 0; for (const v of g(a, b, n)) { s = s + v * (k % 7 + 1); k++; } return s; }
function want(op, neg, a, b, n) {
  let s = 0;
  for (let i = 0; i < n; i++) { let c = REF[op](a + i, b); if (neg) c = !c; s = s + (c ? 1 : 2) * (i % 7 + 1); }
  return s;
}
const GENS = { lt, le, gt, ge };
const NEGS = { lt: notLt, le: notLe, gt: notGt, ge: notGe };
// ints: a + i passes b (less, equal, greater); doubles: halves; NaN either side
const PAIRS = [[0, 20], [-5, 3], [10, 10], [0.5, 9.5], [NaN, 4], [2, NaN], [-0, 0]];
for (let round = 0; round < 60; round++) {
  for (const op of ['lt', 'le', 'gt', 'ge']) {
    for (const [a, b] of PAIRS) {
      check(op + ' ' + a + ' ' + b, sum(GENS[op], a, b, 30), want(op, false, a, b, 30));
      check('!' + op + ' ' + a + ' ' + b, sum(NEGS[op], a, b, 30), want(op, true, a, b, 30));
    }
  }
  for (const [a, b] of PAIRS) {
    let k = 0;
    for (const v of liveLe(a, b, 30)) { check('liveLe ' + a + ' ' + b + ' ' + k, v, a + k <= b); k++; }
    k = 0;
    for (const v of liveGt(a, b, 30)) { check('liveGt ' + a + ' ' + b + ' ' + k, v, a + k > b); k++; }
  }
  for (const [lo, hi, st] of [[0, 25, 1], [25, 0, -1], [0.5, 9, 1], [3, 3, -1], [0, NaN, 1], [-4, 4, 2]]) {
    const got = []; for (const v of rng(lo, hi, st)) got.push(v);
    check('rng ' + lo + ' ' + hi + ' ' + st, got.join(','), rngWant(lo, hi, st).join(','));
  }
}

console.log(bad === 0 ? 'ok' : 'bad ' + bad);
