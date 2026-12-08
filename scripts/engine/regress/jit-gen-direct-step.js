// a for-of's step of a compiled generator whose code from a yield to the next is plain arithmetic, compares and
// jumps runs as a direct step: on the generator's own state array, without a frame. A guard that fails in it (an
// int overflow, a string, a kind change), its back edge's poll or a return leaves the generator suspended at that
// instruction for the usual resume, which must find its registers, its resume register and its PC as the step left
// them. A value sent by next(v) goes through the usual resume, and the next direct step's resume register is undefined
let bad = 0;
function check(what, got, want) { if (!Object.is(got, want)) { bad++; console.log('FAIL', what, got, want); } }

function* range(lo, hi, step = 1) { for (let i = lo; lo < hi ? i <= hi : i >= hi; i += step) yield i; }

// many short ranges, each run to its end (its return), then long ones
{
  let s = 0;
  for (let r = 0; r < 3000; r++) for (const v of range(r, r + 3)) s += v;
  check('short ranges', s, 3000 * 3 * 4 / 2 + 4 * (2999 * 3000) / 2);
  s = 0;
  for (let r = 0; r < 50; r++) for (const v of range(1, 1000)) s += v;
  check('long ranges after short ones', s, 50 * 500500);
}

// an infinite bound (a double compare), a break leaving the generator suspended
{
  let s = 0;
  for (let r = 0; r < 200; r++) for (const v of range(1, Infinity)) { if (v > 50) break; s += v; }
  check('double bound', s, 200 * 1275);
}

// counting down
{
  let s = 0;
  for (let r = 0; r < 200; r++) for (const v of range(10, 1, -1)) s += v * r;
  check('descending', s, 55 * (199 * 200) / 2);
}

// past int32 mid-run: the add's overflow guard fails inside the step
{
  let s = 0;
  for (let r = 0; r < 100; r++) for (const v of range(2147483600, 2147483700, 7)) s += v - 2147483600;
  check('overflow past int32', s, 100 * 7 * (14 * 15) / 2);
}

// double steps
{
  let s = 0;
  for (let r = 0; r < 100; r++) for (const v of range(0.5, 20, 0.25)) s += v;
  check('double steps', s, 100 * 809.75);
}

// a register's kind changing mid-run: x + d with a number, then a string
function* kinds(n, d) { let x = 0; for (let i = 0; i < n; i++) { yield x; x = x + d; } }
{
  let k = '';
  for (let r = 0; r < 50; r++) {
    k = '';
    for (const v of kinds(40, 1)) k += v % 10;
    for (const v of kinds(6, 'a')) k += v;
  }
  check('kind change', k, '012345678901234567890123456789012345678900a0aa0aaa0aaaa0aaaaa');
}

// a return in the middle of the loop
function* upTo(n, stop) { for (let i = 0; i < n; i++) { if (i === stop) return; yield i; } }
{
  let s = 0, c = 0;
  for (let r = 0; r < 2000; r++) for (const v of upTo(20, r % 7)) { s += v; c++; }
  let want = 0, wc = 0;
  for (let r = 0; r < 2000; r++) { const m = r % 7; want += m * (m - 1) / 2; wc += m; }
  check('return mid-loop', s, want);
  check('return mid-loop count', c, wc);
}

// the yield's result: undefined for a for-of's step, after next(42) left 42 in its register. The step only moves
// it (a compare of undefined would bail every step, and the bails would soon turn the direct path off)
function* echo() { let r; for (let i = 0; i < 400; i++) r = yield r; }
function echoUndefined() {
  const g = echo();
  g.next();
  g.next(42);
  let u = 0;
  for (const v of g) if (v === undefined) u++;
  return u;
}
{
  let s = 0;
  for (let r = 0; r < 200; r++) s += echoUndefined();
  check('undefined after a sent value', s, 200 * 398);
}

// two generators of one template stepped in turn: each its own registers
{
  let s = 0;
  for (let r = 0; r < 30; r++) for (const a of range(0, 19)) for (const b of range(a, a + 9)) s += b - a + r;
  check('nested generators', s, 30 * 20 * 45 + 20 * 10 * (29 * 30) / 2);
}

// a suspended generator spread after two steps; steps while the collector runs
{
  const h = range(0, 10);
  h.next(); h.next();
  check('spread after steps', h.next().value + [...h].length, 2 + 8);
  let s = 0, keep = [];
  for (let r = 0; r < 300; r++) {
    const g = range(r, r + 40);
    keep.push(g);
    for (const v of g) { s += v; if ((v & 7) === 0) keep.push({ v, a: [v, v + 1] }); }
    if (keep.length > 500) keep = [];
  }
  check('steps across collections', s, 300 * 41 * 20 + 41 * (299 * 300) / 2);
}

// a bail where the step's usual resume cannot run (no room on the value stack for the generator's 50 registers,
// where its caller's frame still fit): the step throws a RangeError and leaves the generator suspended where it
// bailed, which a later next() resumes from what the bail saved, every register live. Each depth steps the
// generator the depth before started (young, as a direct step needs its state array), then starts the next. A first
// run finds the deepest depth; in the second the last ten bail (a string add), so the direct path stays on
function* wide(n, d) {
  let a0 = 0, a1 = 1, a2 = 2, a3 = 3, a4 = 4, a5 = 5, a6 = 6, a7 = 7;
  let a8 = 8, a9 = 9, a10 = 10, a11 = 11, a12 = 12, a13 = 13, a14 = 14, a15 = 15;
  let a16 = 16, a17 = 17, a18 = 18, a19 = 19, a20 = 20, a21 = 21, a22 = 22, a23 = 23;
  let a24 = 24, a25 = 25, a26 = 26, a27 = 27, a28 = 28, a29 = 29, a30 = 30, a31 = 31;
  let a32 = 32, a33 = 33, a34 = 34, a35 = 35, a36 = 36, a37 = 37, a38 = 38, a39 = 39;
  let a40 = 40, a41 = 41, a42 = 42, a43 = 43, a44 = 44, a45 = 45, a46 = 46, a47 = 47;
  let x = 0;
  for (let i = 0; i < n; i++) { yield x; x = x + d; }
  return a0 + a47;
}
{
  let from = Infinity, deepest = 0;
  const kept = [];
  const deep = (n, g) => {
    let c0 = 0, c1 = 1, c2 = 2, c3 = 3, c4 = 4, c5 = 5, c6 = 6, c7 = 7;
    let c8 = 8, c9 = 9, c10 = 10, c11 = 11, c12 = 12, c13 = 13, c14 = 14, c15 = 15;
    let c16 = 16, c17 = 17, c18 = 18, c19 = 19, c20 = 20, c21 = 21, c22 = 22, c23 = 23;
    let c24 = 24, c25 = 25;
    let k = '';
    for (const v of g) k += v;
    deepest = n;
    const h = wide(4, n >= from ? 'a' : 1);
    h.next();
    if (n >= from - 5) kept.push(h);
    deep(n + 1, h);
    return c0 + c25;
  };
  const run = () => {
    const g = wide(4, 1);
    g.next();
    try { deep(0, g); } catch (e) { check('the value stack runs out', e instanceof RangeError, true); }
  };
  run();
  from = deepest - 10;
  run();
  let left = 0, wrong = 0;
  for (const g of kept) {
    let r = g.next();
    if (r.done) continue;
    left++;
    const vals = [];
    while (!r.done) { vals.push(r.value); r = g.next(); }
    const all = vals.join(',') + '=' + r.value;
    if (!['0a,0aa,0aaa=47', '0aa,0aaa=47', '0aaa=47', '1,2,3=47', '2,3=47', '3=47'].includes(all)) wrong++;
  }
  check('generators left at the end', left > 0, true);
  check('resumed after a bail', wrong, 0);
}

console.log(bad === 0 ? 'ok' : 'FAILED ' + bad);
