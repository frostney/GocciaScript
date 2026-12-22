// optimized regions with inlined callees: an exit from a callee (a property added on a path the warm-up never
// took) resumes its frames in the interpreter, which reads only what each frame's code reads from there (the
// callee's locals at the exit, each caller's after its call, the loop's after the outermost call), so an undefined
// store of a local written before any such read is left out; a local the resumed code reads before writing it
// keeps its undefined (or its hole: a let read before its declaration throws). Most regions here also make a call
// inside a callee that is not inlined (it uses arguments): their callees' registers are covered and scanned from
// the region's entry, so their dead stores go with no undefined stored at the exits, and what earlier calls left
// in those registers (a sibling callee's objects) stays there
let bad = 0;
function check(what, got, want) { if (!Object.is(got, want)) { bad++; console.log('FAIL', what, got, want); } }
function leave(n) { const a = { v: n }, b = [n, n + 1], c = 'k' + n; return a.v + b[1] + c.length - arguments.length; }
function side(o) { let q1, q2, q3, q4, q5, q6; q1 = { v: o.p }; q2 = q1; q3 = { w: q2 }; q4 = q3; q5 = q4.w; q6 = q5; return q6.v; }

// the callee's locals: written on the rare path before they are read, or read there while still undefined
function rare(o, k) {
  let a, b, c, d;
  a = o.p + (leave(k) & 0);
  if (k > 1000000) { o.r1 = k; b = a + 1; c = b * 2; d = c + k; return d; }
  return a;
}
function unread(o, k) {
  let x, y;
  leave(k);
  if (k > 1000000) { o.u1 = k; return typeof x + ':' + typeof y; }
  x = o.p; y = x + 1;
  return y;
}
function rareLoop(os, n, k0) {
  let s = 0, t = '';
  for (let i = 0; i < n; i++) {
    const o = os[i & 1];
    s += side(o);
    s += rare(o, k0 + i);
    s += side(o);
    const u = unread(o, k0 + i);
    if (typeof u === 'string') t += u; else s += u;
  }
  return s + '|' + t;
}
{
  let w = '';
  for (let r = 0; r < 300; r++) w = rareLoop([{ p: 1 }, { p: 2 }], 40, 0);
  check('warm', w, String(20 * (1 + 1 + 1 + 2) + 20 * (2 + 2 + 2 + 3)) + '|');
  check('rare path', rareLoop([{ p: 1 }, { p: 2 }], 4, 1000000 - 1),
    (1 + 1 + 1 + 2) + (2 + 2 + 2 + 3) + (1 + (1000001 + 4) + 1) + (2 + (1000002 + 6) + 2) + '|undefined:undefinedundefined:undefined');
}

// two levels: the outer callee's locals live across the inner call (one written, one still undefined: a sibling
// callee inlined at the same registers left objects there), the inner one exiting; then the loop's own registers
function inner(o, k) { let m, n2; m = o.p * 2; if (k > 1000000) { o.i1 = k; n2 = m + k; return n2; } return m; }
function outer(o, k) {
  let s, t, u, v;
  s = o.p + 10 + (leave(k) & 0);
  const r = inner(o, k);
  if (r > 1e15) { u = 1; v = 2; }
  return s + r + (t === undefined ? 100 : 0) + (u === undefined ? 1000 : 0);
}
function outerLoop(os, n, k0) {
  let acc = 0;
  const tag = { n: 0 };
  for (let i = 0; i < n; i++) { acc += side(os[i & 1]); acc += outer(os[i & 1], k0 + i); tag.n++; }
  return acc + tag.n;
}
{
  let w = 0;
  for (let r = 0; r < 300; r++) w = outerLoop([{ p: 1 }, { p: 2 }], 40, 0);
  check('two levels warm', w, 20 * (1 + 11 + 2 + 1100) + 20 * (2 + 12 + 4 + 1100) + 40);
  let want = 0;
  for (let i = 0; i < 4; i++) {
    const p = i & 1 ? 2 : 1, k = 1000000 - 1 + i;
    want += p + p + 10 + (k > 1000000 ? p * 2 + k : p * 2) + 1100;
  }
  check('two levels rare', outerLoop([{ p: 1 }, { p: 2 }], 4, 1000000 - 1), want + 4);
}

// a let read before its declaration on the rare path: still a hole there (ReferenceError), not undefined
function tdz(o, k) {
  if (k > 1000000) { o.t1 = k; return later + 1; }
  let later = o.p;
  return later;
}
function tdzLoop(os, n, k0) { let s = 0; for (let i = 0; i < n; i++) { s += side(os[i & 1]); s += tdz(os[i & 1], k0 + i); } return s; }
function tdzC(o, k) {
  leave(k);
  if (k > 1000000) { o.t2 = k; return later + 1; }
  let later = o.p;
  return later;
}
function tdzCLoop(os, n, k0) { let s = 0; for (let i = 0; i < n; i++) { s += side(os[i & 1]); s += tdzC(os[i & 1], k0 + i); } return s; }
{
  let w = 0, wc = 0;
  for (let r = 0; r < 300; r++) { w = tdzLoop([{ p: 1 }, { p: 2 }], 40, 0); wc = tdzCLoop([{ p: 1 }, { p: 2 }], 40, 0); }
  check('tdz warm', w, 120);
  check('tdz covered warm', wc, 120);
  let e = 'none';
  try { tdzLoop([{ p: 1 }, { p: 2 }], 4, 1000000 - 1); } catch (x) { e = x.constructor.name; }
  check('tdz rare', e, 'ReferenceError');
  e = 'none';
  try { tdzCLoop([{ p: 1 }, { p: 2 }], 4, 1000000 - 1); } catch (x) { e = x.constructor.name; }
  check('tdz covered rare', e, 'ReferenceError');
}

// collections inside the callee's call (a small nursery under GOCCIA_NURSERY_KB) while its dead locals hold what
// the sibling callee left; then the callee's rare path
function alloc(o, k) {
  let a, b, c, d, e;
  a = leave(k);
  b = { q: o.p, r: a };
  if (k > 1000000) { o.a1 = k; c = b.r; d = c + 1; e = d * 2; return e; }
  return a + b.q;
}
function allocLoop(os, n, k0) { let s = 0; for (let i = 0; i < n; i++) { s += side(os[i & 1]); s += alloc(os[i & 1], k0 + i); } return s; }
{
  function want(n, k0) {
    let s = 0;
    for (let i = 0; i < n; i++) {
      const k = k0 + i, p = i & 1 ? 2 : 1, a = k + k + 1 + ('k' + k).length - 1;
      s += p + (k > 1000000 ? (a + 1) * 2 : a + p);
    }
    return s;
  }
  let ok = true;
  for (let r = 0; r < 300; r++) {
    const got = allocLoop([{ p: 1 }, { p: 2 }], 30, r);
    if (got !== want(30, r)) { ok = false; check('alloc round ' + r, got, want(30, r)); break; }
  }
  check('alloc', ok, true);
  check('alloc rare', allocLoop([{ p: 1 }, { p: 2 }], 6, 1000000 - 3), want(6, 1000000 - 3));
}

// a constructor inlined (its frame's exits keep every register)
function P(x, k) { let t, u; this.x = x; if (k > 1000000) { t = x + 1; u = t; this.y = u; } }
function ctorLoop(n, k0) { let s = 0; for (let i = 0; i < n; i++) { const p = new P(i, k0 + i); s += p.x + (p.y === undefined ? 0 : p.y); } return s; }
{
  let w = 0;
  for (let r = 0; r < 300; r++) w = ctorLoop(30, 0);
  check('ctor warm', w, 435);
  check('ctor rare', ctorLoop(4, 1000000 - 1), 6 + 3 + 4);
}

console.log(bad === 0 ? 'ok' : 'FAILED ' + bad);
