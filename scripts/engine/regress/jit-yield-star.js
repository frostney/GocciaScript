// yield* stepped by compiled code in a generator a compiled for-of steps: the inner generator stepped as a for-of
// steps it and the outer suspended at the yield*, resumed there by the next step. Recursive delegation (trees,
// deep chains), the inner's return value (explicit, none, from inside finally), yield* inside try (catch, finally,
// handlers saved and put back), the consumer's break and throw (the inner closed, its finally run), manual next(v),
// throw(e) and return(v) on a generator suspended in a yield* (the received value and mode reach the inner),
// non-generator iterables and a replaced next (the interpreter's), a running and a done inner, inner generators not
// compiled yet, many objects across the steps, and consumers that are not a compiled for-of (spread, destructuring)
let bad = 0;
function check(what, got, want) { if (!Object.is(got, want)) { bad++; console.log('FAIL', what, got, want); } }
function sumOf(g) { let s = 0; for (const v of g) s += v; return s; }
function listOf(g) { const out = []; for (const v of g) out.push(v); return out.join(','); }

// recursive delegation: a tree's leaves through every level's yield*
function* leaves(d, base) {
  if (d === 0) { yield base; return; }
  yield* leaves(d - 1, base * 2);
  yield* leaves(d - 1, base * 2 + 1);
}
for (let r = 0; r < 60; r++) {
  const got = sumOf(leaves(8, 1)), want = (256 * 511 - 255 * 256 / 2) + 0;
  let w = 0; for (let i = 256; i < 512; i++) w += i;
  if (got !== w) { check('tree ' + r, got, w); break; }
}
// a deep chain (frames, depth): ok or a RangeError
function* chain(n) { if (n === 0) { yield 1; yield 2; return; } yield* chain(n - 1); }
check('chain 200', sumOf(chain(200)), 3);
{
  let msg = 'none';
  try { check('chain 5000', sumOf(chain(5000)), 3); } catch (e) { msg = e.constructor.name; }
  check('chain 5000 ends', msg === 'none' || msg === 'RangeError', true);
}

// the inner's return value
function* retVal(k) { yield k; return k * 10; }
function* retNone(k) { yield k; }
function* retFinally(k) { try { yield k; return k + 1; } finally { yield -k; } }
function* outerRet(k) {
  const a = yield* retVal(k);
  yield a;
  const b = yield* retNone(k);
  yield b === undefined ? 'u' : 'd';
  const c = yield* retFinally(k);
  yield c;
}
for (let r = 0; r < 300; r++) {
  const got = listOf(outerRet(r)), want = [r, r * 10, r, 'u', r, -r, r + 1].join(',');
  if (got !== want) { check('return values ' + r, got, want); break; }
}

// the received value on each for-of step: undefined, as the inner sees it (the outer with and without handlers)
{
  function* recv() { let seen = ''; for (let i = 0; i < 5; i++) { const v = yield { i }; seen += v === undefined ? 'u' : 'd'; } return seen; }
  function* outerRecv() { const s = yield* recv(); yield s; }
  function* outerRecvT() { try { const s = yield* recv(); yield s; } finally { } }
  function lastOf(g) { let l; for (const v of g) l = v; return l; }
  for (let r = 0; r < 300; r++) {
    const got = lastOf(outerRecv()) + lastOf(outerRecvT());
    if (got !== 'uuuuuuuuuu') { check('received ' + r, got, 'uuuuuuuuuu'); break; }
  }
}

// a deep chain with a try at every level: past the handler stack's first size its handlers are put back by
// JitGenStep (the stub leaves a resume that grows the stack to it), the received value still undefined
{
  function* deepT(n) {
    try {
      if (n === 0) { let seen = ''; for (let i = 0; i < 4; i++) { const v = yield i; seen += v === undefined ? 'u' : 'd'; } return seen; }
      return yield* deepT(n - 1);
    } finally { }
  }
  function* top(n) { const s = yield* deepT(n); yield s; }
  function lastOf(g) { let l; for (const v of g) l = v; return l; }
  for (const n of [100, 300, 600]) check('deep try ' + n, lastOf(top(n)), 'uuuu');
}

// compiled generators stepped by a consumer that runs once (interpreted): its for-of steps them through JitGenStep,
// which puts back a yield*'s suspension itself (with handlers and without)
{
  function* recv2() { let seen = ''; for (let i = 0; i < 5; i++) { const v = yield i; seen += v === undefined ? 'u' : 'd'; } return seen; }
  function* plainO() { const s = yield* recv2(); yield s; }
  function* tryO() { try { const s = yield* recv2(); yield s; } finally { } }
  function lastOf(g) { let l; for (const v of g) l = v; return l; }
  for (let r = 0; r < 300; r++) { lastOf(plainO()); lastOf(tryO()); }
  function onceConsumer(mk) { let l; for (const v of mk()) l = v; return l; }
  check('interpreted consumer', onceConsumer(plainO), 'uuuuu');
  check('interpreted consumer, handlers', onceConsumer(tryO), 'uuuuu');
}

// outer generators compiled while one of them is suspended in its yield* (each its own function, compiled on the
// step its count of entries reaches the threshold): that step puts the suspension back in JitGenStep, with the
// outer's handlers and without
{
  function* recvN(n) { let seen = ''; for (let i = 0; i < n; i++) { const v = yield i; seen += v === undefined ? 'u' : 'd'; } return seen; }
  function* t2() { try { const s = yield* recvN(2); yield s; } finally { } }
  function* t3() { try { const s = yield* recvN(3); yield s; } finally { } }
  function* t4() { try { const s = yield* recvN(4); yield s; } finally { } }
  function* t5() { try { const s = yield* recvN(5); yield s; } finally { } }
  function* t6() { try { const s = yield* recvN(6); yield s; } finally { } }
  function* t7() { try { const s = yield* recvN(7); yield s; } finally { } }
  function* p2() { const s = yield* recvN(2); yield s; }
  function* p3() { const s = yield* recvN(3); yield s; }
  function* p4() { const s = yield* recvN(4); yield s; }
  function* p5() { const s = yield* recvN(5); yield s; }
  function* p6() { const s = yield* recvN(6); yield s; }
  function* p7() { const s = yield* recvN(7); yield s; }
  function lastOf(g) { let l; for (const v of g) l = v; return l; }
  // one run of a long delegation: the threshold reached on a step part way through it
  function* t30() { try { const s = yield* recvN(30); yield s; } finally { } }
  function* p30() { const s = yield* recvN(30); yield s; }
  check('compiled in yield* t30', lastOf(t30()), 'u'.repeat(30));
  check('compiled in yield* p30', lastOf(p30()), 'u'.repeat(30));
  const gens = [t2, t3, t4, t5, t6, t7, p2, p3, p4, p5, p6, p7];
  let ok = true;
  for (let r = 0; r < 40 && ok; r++) {
    for (let k = 0; k < gens.length; k++) {
      const got = lastOf(gens[k]()), want = 'u'.repeat(2 + (k % 6));
      if (got !== want) { check('compiled in yield* ' + gens[k].name + ' round ' + r, got, want); ok = false; break; }
    }
  }
}

// yield* inside try: catch and finally in the outer, an inner that throws
function* thrower(n) { for (let i = 0; i < n; i++) yield i; throw new Error('inner' + n); }
function* guarded(n, log) {
  try { yield* thrower(n); } catch (e) { log.push(e.message); yield -1; } finally { log.push('F'); }
  try { try { yield* retVal(n); } finally { log.push('G'); } } catch (e) { log.push('no'); }
}
for (let r = 0; r < 300; r++) {
  const log = [];
  const got = listOf(guarded(3, log)) + '|' + log.join(',');
  if (got !== '0,1,2,-1,3|inner3,F,G') { check('guarded ' + r, got, '0,1,2,-1,3|inner3,F,G'); break; }
}

// the consumer's break and throw: the inner closed (its finally runs once), the outer's finally too
{
  let log = '';
  function* innerF(n) { try { for (let i = 0; i < n; i++) yield i; } finally { log += 'i'; } }
  function* outerF(n) { try { yield* innerF(n); } finally { log += 'o'; } }
  let ok = true;
  for (let r = 0; r < 300; r++) {
    log = '';
    let s = 0;
    for (const v of outerF(10)) { if (v === 4) break; s += v; }
    let msg = '';
    try { for (const v of outerF(10)) { if (v === 6) throw new Error('t'); } } catch (e) { msg = e.message; }
    if (s !== 6 || msg !== 't' || log !== 'ioio') { check('break/throw ' + r, [s, msg, log].join(), '6,t,ioio'); ok = false; break; }
  }
}

// manual next(v), throw(e), return(v) on a generator suspended in a compiled yield* (after for-of steps warmed it)
{
  function* echo() { let got = ''; while (true) { const v = yield got; got += String(v); if (v === 'end') return got; } }
  function* outerE() { const r = yield* echo(); yield 'r:' + r; }
  for (let w = 0; w < 300; w++) { let n = 0; for (const v of outerE()) { if (++n > 3) break; } }
  const g = outerE();
  g.next('ignored');
  g.next('a');
  check('next value', g.next('b').value, 'ab');
  check('next end', g.next('end').value, 'r:abend');
  function* catcher() { while (true) { try { yield 1; } catch (e) { yield 'caught ' + e; } } }
  function* outerC() { yield* catcher(); }
  for (let w = 0; w < 300; w++) { let n = 0; for (const v of outerC()) { if (++n > 3) break; } }
  const c = outerC();
  c.next();
  check('throw reaches inner', c.throw('x').value, 'caught x');
  check('after throw', c.next().value, 1);
  let fin = '';
  function* closer() { try { yield 1; yield 2; } finally { fin += 'c'; } }
  function* outerR() { yield* closer(); yield 3; }
  for (let w = 0; w < 300; w++) { let n = 0; for (const v of outerR()) { if (++n > 1) break; } }
  fin = '';
  const q = outerR();
  q.next();
  check('return through', JSON.stringify(q.return(9)), '{"value":9,"done":true}');
  check('inner closed', fin, 'c');
}

// non-generator iterables, a replaced next, a running inner, a done inner
{
  function* overArr(a) { yield* a; }
  function* overStr(s) { yield* s; }
  const custom = { [Symbol.iterator]() { let i = 0; return { next() { return { value: i, done: i++ >= 3 }; } }; } };
  function* overCustom() { yield* custom; }
  let ok = true;
  for (let r = 0; r < 300; r++) {
    if (sumOf(overArr([1, 2, 3])) !== 6 || listOf(overStr('ab')) !== 'a,b' || sumOf(overCustom()) !== 3) { ok = false; break; }
  }
  check('iterables', ok, true);
  function* plain() { yield 1; yield 2; }
  function* overPatched() { const it = plain(); it.next = function () { return { value: 'p', done: this.n++ > 1 }; }; it.n = 0; yield* it; }
  check('replaced next', listOf(overPatched()), 'p,p');
  let self;
  function* selfish() { yield* self; }
  self = selfish();
  let msg = 'none';
  try { for (const v of self) { } } catch (e) { msg = e.constructor.name; }
  check('running inner', msg, 'TypeError');
  function* overDone() { const it = plain(); for (const v of it) { } const r = yield* it; yield r === undefined ? 'u' : 'd'; }
  check('done inner', listOf(overDone()), 'u');
}

// inner generators not compiled yet: a fresh one each round
for (let r = 0; r < 50; r++) {
  const inner = (function () { return function* (n) { for (let i = 0; i < n; i++) yield i + r; return r; }; })();
  function* outer() { const x = yield* inner(20); yield x; }
  let want = r; for (let i = 0; i < 20; i++) want += i + r;
  const got = sumOf(outer());
  if (got !== want) { check('fresh ' + r, got, want); break; }
}

// many objects across the steps (nursery moves of both generators, their states and the values)
{
  function* objs(n) { for (let i = 0; i < n; i++) { const o = { i, s: 'x' + i, a: [i, { j: i }] }; yield o; o.a[1].j++; } return { end: n }; }
  function* wrap(n) { const e = yield* objs(n); yield { i: e.end, s: '', a: [0, { j: 0 }] }; }
  let s = 0;
  for (let r = 0; r < 40; r++) for (const o of wrap(500)) s += o.i + o.a[1].j + o.s.length;
  let w = 0; for (let i = 0; i < 500; i++) w += i + i + ('x' + i).length;
  check('objects', s, (w + 500) * 40);
}

// consumers that are not a compiled for-of
{
  function* inner3() { yield 1; yield 2; return 3; }
  function* outer3() { const r = yield* inner3(); yield r; }
  let ok = true;
  for (let r = 0; r < 300; r++) {
    const [a, b, c] = outer3();
    if ([...outer3()].join() !== '1,2,3' || Array.from(outer3()).join() !== '1,2,3' || a + b + c !== 6) { ok = false; break; }
  }
  check('other consumers', ok, true);
}

console.log(bad === 0 ? 'ok' : 'FAILED ' + bad);
