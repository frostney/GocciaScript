// a compiled for-of's step of a generator whose code has its own resume entry: every register the body reads after a
// yield must come back (an odd and an even count, more than the copy moves at once), the resumed yield's register
// must read undefined, a yield* must step its inner generator, and the steps the entry leaves to the generic path
// (handlers, upvalues, a deep chain) or to JitGenStepAfter (a return, a throw, an exit) must give what they gave
let bad = 0;
function check(what, got, want) { if (!Object.is(got, want)) { bad++; console.log('FAIL', what, got, want); } }

// registers live across a yield: an odd number, then an even number, of locals the body reads after each step
function* odd(n) {
  let a = 1, b = 2, c = 3, d = 4, e = 5, f = 6, g = 7;
  for (let i = 0; i < n; i++) { const r = yield a + b * c - d + e * f - g + i; a = b; b = c; c = d; d = e; e = f; f = g; g = i + (r === undefined ? 1 : 100); }
}
function* even(n) {
  let a = 1, b = 2, c = 3, d = 4, e = 5, f = 6, g = 7, h = 8;
  for (let i = 0; i < n; i++) { const r = yield a - b + c - d + e - f + g - h + i; a = b; b = c; c = d; d = e; e = f; f = g; g = h; h = i + (r === undefined ? 2 : 200); }
}
function sumOf(gen) { let t = 0; for (const v of gen) t += v; return t; }
function odd0(n) { let a = 1, b = 2, c = 3, d = 4, e = 5, f = 6, g = 7, t = 0; for (let i = 0; i < n; i++) { t += a + b * c - d + e * f - g + i; a = b; b = c; c = d; d = e; e = f; f = g; g = i + 1; } return t; }
function even0(n) { let a = 1, b = 2, c = 3, d = 4, e = 5, f = 6, g = 7, h = 8, t = 0; for (let i = 0; i < n; i++) { t += a - b + c - d + e - f + g - h + i; a = b; b = c; c = d; d = e; e = f; f = g; g = h; h = i + 2; } return t; }
{
  let o = 0, e = 0;
  for (let r = 0; r < 300; r++) { o += sumOf(odd(50)); e += sumOf(even(50)); }
  check('odd register count', o, odd0(50) * 300);
  check('even register count', e, even0(50) * 300);
}

// a chain of generators as lazy collections build them (map over filter over a range), with yield*
function* range(lo, hi) { for (let i = lo; i < hi; i++) yield i; }
function* filter(it, fn) { for (const x of it) if (fn(x)) yield x; }
function* map(it, fn) { let i = 0; for (const x of it) yield fn(x, i++); }
function* concat(a, b) { yield* a; yield* b; }
{
  let t = 0;
  for (let r = 0; r < 200; r++)
    for (const v of map(filter(concat(range(0, 30), range(100, 130)), x => x % 3 !== 0), (x, i) => x * 2 + i)) t += v;
  let want = 0, j = 0;
  for (let x = 0; x < 130; x++) if ((x < 30 || x >= 100) && x % 3 !== 0) want += x * 2 + j++;
  check('chain with yield*', t, want * 200);
}

// values sent back into the resumed yield (next(v)) and the default undefined from for-of
function* echo() { let last = 'start'; for (;;) { const r = yield last; last = r === undefined ? 'u' : r; } }
{
  const g = echo(); let s = '';
  for (let i = 0; i < 2000; i++) { const v = g.next(i % 2 ? 'x' : undefined).value; if (i < 4 || i > 1996) s += v; }
  check('sent values', s, 'startxuxxux');
  let n = 0;
  for (const v of echo()) { if (v !== (n === 0 ? 'start' : 'u')) { check('for-of resumes with undefined', v, 'u'); break; } if (++n >= 3000) break; }
}

// a generator with try/finally (handlers put back by the generic path) and one that captures its registers
function* guarded(n, log) { try { for (let i = 0; i < n; i++) { try { yield i; } finally { log.c++; } } } finally { log.done++; } }
function* capturing(n) { let k = 0; const inc = () => ++k; for (let i = 0; i < n; i++) yield inc() + i; }
{
  const log = { c: 0, done: 0 }; let t = 0;
  for (let r = 0; r < 300; r++) for (const v of guarded(20, log)) t += v;
  check('handlers: values', t, 190 * 300);
  check('handlers: finally per step', log.c, 6000);
  check('handlers: outer finally', log.done, 300);
  let c = 0;
  for (let r = 0; r < 300; r++) for (const v of capturing(20)) c += v;
  check('captured registers', c, 400 * 300);
}

// leaving the loop early (return), a throw from the body, a return value, an exit to the interpreter mid-body
function* thrower(n) { for (let i = 0; i < n; i++) { if (i === n - 1) throw new Error('boom ' + i); yield i; } }
function* retval() { yield 1; yield 2; return 99; }
function* mixed(n) { for (let i = 0; i < n; i++) { const o = i % 97 === 0 ? { k: 'odd' + i } : i; yield typeof o === 'object' ? o.k.length : o; } }
{
  let t = 0, caught = 0;
  for (let r = 0; r < 300; r++) {
    for (const v of range(0, 1000)) { if (v > 5) break; t += v; }
    try { for (const v of thrower(10)) t += v; } catch (e) { if (e.message === 'boom 9') caught++; }
  }
  check('break and throw: values', t, (15 + 36) * 300);
  check('break and throw: caught', caught, 300);
  let rv = 0;
  for (let r = 0; r < 300; r++) { const g = retval(); let s = 0; for (const v of g) s += v; rv += s === 3 && g.next().value === undefined ? 1 : 0; }
  check('return ends the loop', rv, 300);
  function delegate() { return (function* () { const x = yield* retval(); yield x; })(); }
  let d = 0;
  for (let r = 0; r < 300; r++) for (const v of delegate()) d += v;
  check('yield* return value', d, 102 * 300);
  let m = 0;
  for (let r = 0; r < 100; r++) for (const v of mixed(300)) m += v;
  let mw = 0; for (let i = 0; i < 300; i++) mw += i % 97 === 0 ? ('odd' + i).length : i;
  check('a mid-body change of kind', m, mw * 100);
}

// a deep chain of nested generators (the JIT depth and the frame checks) and allocation in the body (collections)
function* nest(d) { if (d === 0) { yield 1; return; } for (const v of nest(d - 1)) yield v + 1; }
function* alloc(n) { for (let i = 0; i < n; i++) yield { i, s: 'v' + i, a: [i, i + 1] }; }
{
  let t = 0;
  for (let r = 0; r < 20; r++) for (const v of nest(150)) t += v;
  check('deep chain', t, 151 * 20);
  let s = 0;
  for (let r = 0; r < 30; r++) for (const o of alloc(500)) s += o.a[1] - o.i + o.s.length;
  let sw = 0; for (let i = 0; i < 500; i++) sw += 1 + ('v' + i).length;
  check('allocating body', s, sw * 30);
}

console.log(bad === 0 ? 'ok' : 'FAILED ' + bad);
if (bad) throw new Error('generator-resume-entry: ' + bad + ' failures');
