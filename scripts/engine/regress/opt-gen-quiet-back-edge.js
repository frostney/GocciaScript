// a generator's loop that yields on some iterations only: its back edge from an iteration that yielded nothing
// goes into the loop's optimized region, which leaves at each yield and is entered again on the next quiet
// iteration. Filters over arrays and generators, a predicate whose values change kind (the region deopts),
// predicates of several functions in turn (a polymorphic call whose dispatch misses: its regions go and come back
// inlining the predicate of the moment), a consumer that stops early, and loops nested in one another
let bad = 0;
function check(what, got, want) { if (!Object.is(got, want)) { bad++; console.log('FAIL', what, got, want); } }

function* upto(n) { for (let i = 0; i < n; i++) yield i; }
function filter(fn) { return function* (data) { let i = 0; for (const d of data) { if (!fn(d, i++)) continue; yield d; } }; }
function sumOf(g) { let s = 0; let k = 1; for (const v of g) { s = s + v * k; k = k % 5 + 1; } return s; }
function want(n, fn) { let s = 0; let k = 1; for (let i = 0; i < n; i++) if (fn(i, i)) { s = s + i * k; k = k % 5 + 1; } return s; }

// multiples of m among 0 .. n - 1, from a generator and from an array
const ARR = [];
for (let i = 0; i < 3000; i++) ARR.push(i);
for (let round = 0; round < 30; round++) {
  for (const m of [1, 2, 7, 97, 5000]) {
    const p = x => x % m === 0;
    check('gen ' + m, sumOf(filter(p)(upto(3000))), want(3000, p));
    check('arr ' + m, sumOf(filter(p)(ARR)), want(3000, p));
  }
}

// predicates of five functions, one after another, each for long enough to miss the dispatch many times
const PREDS = [x => x % 3 === 0, x => (x & 7) === 1, x => x % 10 < 3, x => x > 2500, x => (x ^ 5) % 4 === 0];
for (let round = 0; round < 4; round++) {
  for (let j = 0; j < PREDS.length; j++) {
    for (let k = 0; k < 6; k++) check('phase ' + j, sumOf(filter(PREDS[j])(upto(3000))), want(3000, PREDS[j]));
  }
}

// a predicate whose result is an int, then a double, then a string, then an object: the region deopts on the way
const MIXED = [];
for (let i = 0; i < 2000; i++) MIXED.push(i < 500 ? i : i < 1000 ? i + 0.5 : i < 1500 ? 's' + i : { v: i });
function* keep(data) { let n = 0; for (const d of data) { n = n + 1; if (typeof d === 'number' ? d % 3 !== 0 : n % 4 !== 0) continue; yield n; } }
let mixed = 0; for (const v of keep(MIXED)) mixed = mixed + v;
let mixedWant = 0; for (let n = 1; n <= 2000; n++) { const d = MIXED[n - 1]; if (typeof d === 'number' ? d % 3 === 0 : n % 4 === 0) mixedWant = mixedWant + n; }
check('mixed', mixed, mixedWant);

// a consumer that stops after a few values: the generator is closed while suspended in the loop
function firstK(g, k) { const r = []; for (const v of g) { r.push(v); if (r.length === k) break; } return r.join(','); }
for (let round = 0; round < 200; round++) check('firstK', firstK(filter(x => x % 11 === 5)(upto(5000)), 4), '5,16,27,38');

// nested loops: the inner one yields now and then, the outer one never directly
function* pairs(n) {
  for (let a = 0; a < n; a++) {
    let b = 0;
    while (b < n) { b = b + 1; if ((a * 31 + b * 17) % 13 !== 0) continue; yield a * 1000 + b; }
  }
}
let ps = 0; let pc = 0; for (const v of pairs(120)) { ps = ps + v; pc++; }
let pw = 0; let pwc = 0;
for (let a = 0; a < 120; a++) for (let b = 1; b <= 120; b++) if ((a * 31 + b * 17) % 13 === 0) { pw = pw + a * 1000 + b; pwc++; }
check('pairs sum', ps, pw); check('pairs count', pc, pwc);

console.log(bad === 0 ? 'ok' : 'bad ' + bad);
