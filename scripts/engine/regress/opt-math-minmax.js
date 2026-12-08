// Math.max and Math.min of two numbers, computed inline by the optimizing tier: either a NaN gives NaN, equal
// values keep their sign (max(+0, -0) is +0, min -0), ints and doubles mix, and the callee is checked (another
// function in Math.max runs instead; other argument counts take the call)
let bad = 0;
function check(what, got, want) { if (!Object.is(got, want)) { bad++; console.log('FAIL', what, got, want); } }

const pairs = [
  [1, 2], [2, 1], [-1, -2], [1.5, 1.25], [0, -0], [-0, 0], [-0, -0], [0, 0], [NaN, 1], [1, NaN], [NaN, NaN],
  [Infinity, -Infinity], [-Infinity, 3], [2147483647, 2147483648], [-5, 5.5], [3, 3], [1e308, -1e308],
];
function maxOf(a, b) { return a > b ? a : b < a ? a : (a !== a || b !== b) ? NaN : (a === 0 && b === 0) ? (Object.is(a, -0) && Object.is(b, -0) ? -0 : 0) : b; }
function minOf(a, b) { return a < b ? a : b > a ? a : (a !== a || b !== b) ? NaN : (a === 0 && b === 0) ? (Object.is(a, 0) && Object.is(b, 0) ? 0 : -0) : b; }

// each pair in a hot loop of its own: max and min written to arrays, read back with Object.is
function both(a, b, n, out) {
  let m = 0, k = 0;
  for (let i = 0; i < n; i++) {
    m = Math.max(a, b);
    k = Math.min(a, b);
  }
  out[0] = m; out[1] = k;
}
{
  const out = [0, 0];
  for (let r = 0; r < 3; r++) {
    for (const [a, b] of pairs) {
      both(a, b, 200, out);
      check(`max(${a}, ${b})`, out[0], maxOf(a, b));
      check(`min(${a}, ${b})`, out[1], minOf(a, b));
    }
  }
}

// over arrays of numbers: a running maximum and minimum, ints then doubles then a NaN
function range(xs) {
  let hi = -Infinity, lo = Infinity;
  for (let i = 0; i < xs.length; i++) { hi = Math.max(hi, xs[i]); lo = Math.min(xs[i], lo); }
  return [hi, lo];
}
{
  const ints = [], dbls = [];
  for (let i = 0; i < 100; i++) { ints.push((i * 37) % 101 - 50); dbls.push(((i * 37) % 101 - 50) / 4); }
  for (let r = 0; r < 100; r++) {
    const [h1, l1] = range(ints);
    check('ints max', h1, 50); check('ints min', l1, -50);
    const [h2, l2] = range(dbls);
    check('doubles max', h2, 12.5); check('doubles min', l2, -12.5);
  }
  const withNaN = dbls.slice(); withNaN[40] = NaN;
  const [h3, l3] = range(withNaN);
  check('a NaN among them, max', h3, NaN); check('a NaN among them, min', l3, NaN);
  const zeros = [0, -0, 0, -0];
  const [h4, l4] = range(zeros);
  check('zeros max', h4, 0); check('zeros min', l4, -0);
}

// the scene's use: a clamped dot product raised to a power
function gloss(xs, s) {
  let t = 0;
  for (let i = 0; i < xs.length; i++) t += Math.max(xs[i], 0) ** s;
  return t;
}
{
  const xs = [];
  for (let i = 0; i < 64; i++) xs.push(Math.sin(i) * 0.5);
  let want = 0;
  for (let i = 0; i < 64; i++) want += (xs[i] > 0 ? xs[i] : 0) ** 3;
  for (let r = 0; r < 200; r++) check('clamped powers', gloss(xs, 3), want);
}

// other argument counts, and a strings' compare (ToNumber): the call itself
function counts(a, b, c, n) {
  let s = 0;
  for (let i = 0; i < n; i++) s += Math.max(a, b, c) + Math.min(a) + Math.max() + Math.min(a, b, c);
  return s;
}
function strs(a, b, n) {
  let s = 0;
  for (let i = 0; i < n; i++) s += Math.max(a, b);
  return s;
}
{
  for (let r = 0; r < 200; r++) check('three, one and no arguments', counts(1, 5, 3, 50), 50 * (5 + 1 - Infinity + 1));
  for (let r = 0; r < 200; r++) check('number strings', strs('7', '3', 10), 70);
  check('number strings after numbers', strs(2, 9, 10), 90);
}

// Math.max replaced once the loop is compiled, by a function or by another native (Math.min): the replacement
// runs, given both arguments (the second one new each time round)
{
  const pick = (xs) => { let t = 0; for (let i = 0; i < xs.length; i++) t += Math.max(xs[i], i * 2 - 3); return t; };
  const xs = [0, 2, 4, -3, 6];
  const sum = (f) => { let t = 0; for (let i = 0; i < xs.length; i++) t += f(xs[i], i * 2 - 3); return t; };
  const saved = Math.max, min = Math.min;
  const want = sum((a, b) => (a > b ? a : b));
  let got = 0;
  for (let r = 0; r < 300; r++) got += pick(xs);
  check('Math.max', got, 300 * want);
  const tens = (a, b) => a * 10 + b;
  Math.max = tens;
  check('Math.max replaced', pick(xs), sum(tens));
  Math.max = saved;
  got = 0;
  for (let r = 0; r < 300; r++) got += pick(xs);
  check('Math.max restored', got, 300 * want);
}
// (each loop compiled with Math.max inline before it is replaced: by another native, Math.min; in an inlined
// callee, whose registers a failed guard rebuilds, by a function given both arguments)
{
  const xs = [0, 2, 4, -3, 6];
  const sum = (f) => { let t = 0; for (let i = 0; i < xs.length; i++) t += f(xs[i], i * 2 - 3); return t; };
  const saved = Math.max, min = Math.min;
  const want = sum((a, b) => (a > b ? a : b));
  const pickN = (xs) => { let t = 0; for (let i = 0; i < xs.length; i++) t += Math.max(xs[i], i * 2 - 3); return t; };
  let got = 0;
  for (let r = 0; r < 300; r++) got += pickN(xs);
  check('Math.max (before Math.min)', got, 300 * want);
  Math.max = min;
  check('Math.max replaced by Math.min', pickN(xs), sum((a, b) => (a < b ? a : b)));
  Math.max = saved;
  const mx = (a, b) => Math.max(a, b * 2 - 3);
  const pickI = (xs) => { let t = 0; for (let i = 0; i < xs.length; i++) t += mx(xs[i], i); return t; };
  got = 0;
  for (let r = 0; r < 300; r++) got += pickI(xs);
  check('Math.max in an inlined callee', got, 300 * want);
  const tens = (a, b) => a * 10 + b;
  Math.max = tens;
  check('Math.max in an inlined callee replaced', pickI(xs), sum(tens));
  Math.max = saved;
}

console.log(bad === 0 ? 'ok' : 'FAILED ' + bad);
