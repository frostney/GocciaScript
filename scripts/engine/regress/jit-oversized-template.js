// goccia-flags: --unsafe-function-constructor
// a template whose baseline code would pass the JIT's code size limit (a long run-once initializer: a large array
// literal, here with a numeric loop so the optimizing tier's state is set up too) stays interpreted once its
// compilation stops at the limit: its calls give the same results, and templates compiled after it run compiled
let bad = 0;
function check(what, got, want) { if (!Object.is(got, want)) { bad++; console.log('FAIL', what, got, want); } }

const N = 100000;
const parts = [];
for (let i = 0; i < N; i++) parts.push(String((i * 7) % 10));
const big = new Function('k', 'let s = 0; for (let i = 0; i < k; i++) s += i * 2; const a = [' + parts.join(',') +
  ']; return a.length * 1000 + a[k] + s;');
function wantBig(k) { let s = 0; for (let i = 0; i < k; i++) s += i * 2; return N * 1000 + (k * 7) % 10 + s; }

function hot(n) { let s = 0; for (let i = 0; i < n; i++) s = (s * 31 + i) % 1000003; return s; }
let wantHot = 0; for (let i = 0; i < 500; i++) wantHot = (wantHot * 31 + i) % 1000003;

for (let r = 0; r < 30; r++) {
  check('big ' + r, big(r + 3), wantBig(r + 3));
  check('hot ' + r, hot(500), wantHot);
}
console.log(bad === 0 ? 'ok' : 'FAILED ' + bad);
