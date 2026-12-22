// compiled for-of steps of a generator through the shared step stub: the live registers copied back (counts
// around the four-at-a-time copy's edges, and past the yield's own limit), the rest undefined, the yield's own
// value undefined on each next() (a register that held something before), handlers put back for yields inside
// try (one, two, three nested; catch, finally, a for-of's own close), a break and a throw out of the consumer,
// generators not compiled yet, deep nesting of generator pipelines (frames, depth), and many fresh objects
// live across each yield (nursery moves of the generator and its state)
let bad = 0;
function check(what, got, want) { if (!Object.is(got, want)) { bad++; console.log('FAIL', what, got, want); } }

// live register counts 1 .. 9 and 40
function* live1(n) { for (let i = 0; i < n; i++) yield i; }
function* live4(n) { let a = 1, b = 2; for (let i = 0; i < n; i++) { a += i; yield a + b; } }
function* live5(n) { let a = 1, b = 2, c = 3; for (let i = 0; i < n; i++) { a += i; c ^= a; yield a + b + c; } }
function* live8(n) {
  let a = 1, b = 2, c = 3, d = 4, e = 5, f = 6;
  for (let i = 0; i < n; i++) { a += i; f += a % 7; yield a + b + c + d + e + f; }
}
function* live9(n) {
  let a = 1, b = 2, c = 3, d = 4, e = 5, f = 6, g = 7;
  for (let i = 0; i < n; i++) { a += i; g += a % 5; yield a + b + c + d + e + f + g; }
}
function* live40(n) {
  let a0 = 1, a1 = 2, a2 = 3, a3 = 4, a4 = 5, a5 = 6, a6 = 7, a7 = 8, a8 = 9, a9 = 10;
  let b0 = 1, b1 = 2, b2 = 3, b3 = 4, b4 = 5, b5 = 6, b6 = 7, b7 = 8, b8 = 9, b9 = 10;
  let c0 = 1, c1 = 2, c2 = 3, c3 = 4, c4 = 5, c5 = 6, c6 = 7, c7 = 8, c8 = 9, c9 = 10;
  let d0 = 1, d1 = 2, d2 = 3, d3 = 4, d4 = 5, d5 = 6, d6 = 7, d7 = 8;
  for (let i = 0; i < n; i++) {
    a0++; b9 += i; c5 += a0; d7 += c5 % 3;
    yield a0 + a1 + a2 + a3 + a4 + a5 + a6 + a7 + a8 + a9 + b0 + b1 + b2 + b3 + b4 + b5 + b6 + b7 + b8 + b9 +
      c0 + c1 + c2 + c3 + c4 + c5 + c6 + c7 + c8 + c9 + d0 + d1 + d2 + d3 + d4 + d5 + d6 + d7;
  }
}
function sumOf(g) { let s = 0; for (const v of g) s += v; return s; }
function refLive(kind, n) {
  let s = 0;
  if (kind === 1) for (let i = 0; i < n; i++) s += i;
  if (kind === 4) { let a = 1; for (let i = 0; i < n; i++) { a += i; s += a + 2; } }
  if (kind === 5) { let a = 1, c = 3; for (let i = 0; i < n; i++) { a += i; c ^= a; s += a + 2 + c; } }
  if (kind === 8) { let a = 1, f = 6; for (let i = 0; i < n; i++) { a += i; f += a % 7; s += a + 14 + f; } }
  if (kind === 9) { let a = 1, g = 7; for (let i = 0; i < n; i++) { a += i; g += a % 5; s += a + 20 + g; } }
  if (kind === 40) {
    let a0 = 1, b9 = 10, c5 = 6, d7 = 8;
    for (let i = 0; i < n; i++) { a0++; b9 += i; c5 += a0; d7 += c5 % 3; s += a0 + b9 + c5 + d7 + 176; }
  }
  return s;
}
const gens = { 1: live1, 4: live4, 5: live5, 8: live8, 9: live9, 40: live40 };
for (let r = 0; r < 400; r++) for (const k in gens) {
  const got = sumOf(gens[k](30)), want = refLive(+k, 30);
  if (got !== want) { check('live ' + k + ' round ' + r, got, want); break; }
}

// the yield's value: undefined on every next() of a for-of, even where the register held a value before
function* echo(n) {
  let seen = '';
  for (let i = 0; i < n; i++) { const x = { i }; const v = yield x.i * 2; seen += v === undefined ? 'u' : 'd'; }
  yield seen;
}
function lastOf(g) { let l; for (const v of g) l = v; return l; }
for (let r = 0; r < 300; r++) { const got = lastOf(echo(12)); if (got !== 'u'.repeat(12)) { check('echo ' + r, got, 'u'.repeat(12)); break; } }

// handlers: one, two and three around the yield; a catch the consumer's throw must not reach
function* oneTry(n) { let c = 0; for (let i = 0; i < n; i++) { try { yield i; } finally { c++; } } yield -c; }
function* twoTry(n) {
  let c = 0;
  for (let i = 0; i < n; i++) {
    try { try { yield i; if (i % 4 === 3) throw i; } finally { c += 2; } } catch (e) { c += e; }
  }
  yield -c;
}
function* threeTry(n) {
  let c = 0;
  try {
    for (let i = 0; i < n; i++) {
      try { try { yield i; } catch (e) { c -= 1000; } finally { c += 1; } } finally { c += 10; }
    }
  } finally { c += 100; }
  yield -c;
}
function* inner(n) { for (let i = 0; i < n; i++) yield i; }
function* forOfInside(n) { let c = 0; for (const v of inner(n)) { c += v; yield c; } }
function refTwo(n) { let c = 0, s = 0; for (let i = 0; i < n; i++) { s += i; c += 2; if (i % 4 === 3) c += i; } return s - c; }
function refThree(n) { let s = 0; for (let i = 0; i < n; i++) s += i; return s - (n * 11 + 100); }
function refInside(n) { let c = 0, s = 0; for (let i = 0; i < n; i++) { c += i; s += c; } return s; }
for (let r = 0; r < 300; r++) {
  const got = [sumOf(oneTry(20)), sumOf(twoTry(20)), sumOf(threeTry(20)), sumOf(forOfInside(20))].join();
  const want = [190 - 20, refTwo(20), refThree(20), refInside(20)].join();
  if (got !== want) { check('handlers ' + r, got, want); break; }
}

// a break and a throw out of the consumer: finally blocks run once, the catch inside does not see the throw
function brk(gen, at) { let s = 0; for (const v of gen) { if (v === at) break; s += v; } return s; }
function thr(gen, at) { let s = 0; try { for (const v of gen) { if (v === at) throw new Error('x' + v); s += v; } } catch (e) { s = e.message; } return s; }
{
  let log = '';
  function* guarded(n) { try { for (let i = 0; i < n; i++) { try { yield i; } catch (e) { log += 'C'; } } } finally { log += 'F'; } }
  let ok = true;
  for (let r = 0; r < 300; r++) {
    log = '';
    const a = brk(guarded(10), 5), b = thr(guarded(10), 7);
    if (a !== 10 || b !== 'x7' || log !== 'FF') { check('break/throw ' + r, [a, b, log].join(), '10,x7,FF'); ok = false; break; }
  }
}

// a generator stepped before and while it is compiled (a fresh function each round, so its first steps are not)
for (let r = 0; r < 50; r++) {
  const mk = (function () { return function* (n) { let t = r; for (let i = 0; i < n; i++) { t += i; yield t; } }; })();
  const got = sumOf(mk(200));
  let want = 0, t = r; for (let i = 0; i < 200; i++) { t += i; want += t; }
  if (got !== want) { check('fresh ' + r, got, want); break; }
}

// pipelines nested deep: each stage a generator stepping the one below it (frames and depth)
function* stage(src, k) { for (const v of src) yield v + k; }
function pipeline(depth, n) { let g = live1(n); for (let d = 0; d < depth; d++) g = stage(g, 1); return sumOf(g); }
for (const depth of [1, 10, 100, 400]) check('pipeline ' + depth, pipeline(depth, 50), 50 * 49 / 2 + 50 * depth);
{
  let msg = 'none';
  try { check('pipeline 3000', pipeline(3000, 5), 10 + 5 * 3000); } catch (e) { msg = e.constructor.name; }
  check('pipeline 3000 ends', msg === 'none' || msg === 'RangeError', true);
}

// a recursive generator (a tree) through for-of: its handlers stack up level by level
function* tree(d) { if (d === 0) { yield 1; return; } try { for (const v of tree(d - 1)) yield v; for (const v of tree(d - 1)) yield v; } finally { } }
check('tree', sumOf(tree(12)), 4096);

// many fresh objects live across each yield
function* objs(n) { for (let i = 0; i < n; i++) { const o = { i, s: 'x' + i, a: [i, i + 1, { j: i }] }; yield o; o.a[2].j++; } }
{
  let s = 0;
  for (let r = 0; r < 40; r++) for (const o of objs(500)) s += o.i + o.a[1] + o.a[2].j + o.s.length;
  let want = 0; for (let i = 0; i < 500; i++) want += i + i + 1 + i + ('x' + i).length;
  check('objects', s, want * 40);
}

console.log(bad === 0 ? 'ok' : 'FAILED ' + bad);
