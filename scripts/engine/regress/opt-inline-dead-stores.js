// optimized regions with inlined callees: an undefined store that no code reads is left out (a callee's locals
// declared before use, its registers past its parameters), and an exit from the callee stores undefined into those
// registers instead, because the interpreter's frames made there are scanned by the collector (a call the region
// makes between two inlined calls leaves its dead values in them); a value just stored into a register is used
// from rax without a reload, only when no jump lands between; the stack and frame room of every callee inlined
// under a call is checked once at that call; a sloppy callee's this is checked to be an object unless a property
// get on the same register just did
let bad = 0;
function check(what, got, want) { if (!Object.is(got, want)) { bad++; console.log('FAIL', what, got, want); } }

// a local that stays undefined on some paths: its undefined store is read and must stay
function pick(c, v) { let x; if (c) x = v; return x; }
function pickMany(n) {
  let s = 0, u = 0;
  for (let i = 0; i < n; i++) { const r = pick(i % 3 === 0, i); if (r === undefined) u++; else s += r; }
  return s + ':' + u;
}
{
  let ok = true;
  for (let r = 0; r < 60; r++) if (pickMany(300) !== '14850:200') { ok = false; check('pick round ' + r, pickMany(300), '14850:200'); break; }
  check('pick', ok, true);
}

// a callee whose late locals are never read: their stores dropped; it deopts (a string where ints were) right
// after a call the region makes that is not inlined (arguments: never inlined) and that leaves objects in the
// registers past the region's own; the deopt's frames, then a collection in them (a small nursery, --gc-verify)
function leave(n) {
  const a = { v: n }, b = { v: n + 1 }, c = [n, n], d = { w: a }, e = { x: b }, f = 'k' + n, g = [a, b, c];
  return a.v + b.v + c[1] + d.w.v + e.x.v + f.length + g.length + arguments.length;
}
function late(o, k) {
  let a, b, c, d, e, f, g, h;
  a = o.p;
  b = a + k;
  if (k > 1e9) { c = 1; d = 2; e = 3; f = 4; g = 5; h = 6; }
  return b + o.q;
}
function lateLoop(objs, n) {
  let s = 0;
  for (let i = 0; i < n; i++) {
    s += leave(i) & 7;
    const v = late(objs[i % objs.length], i);
    s += typeof v === 'number' ? v : v.length;
  }
  return s;
}
{
  const ints = [{ p: 1, q: 2 }, { p: 3, q: 4 }];
  let w = 0;
  for (let i = 0; i < 400; i++) w += (lateLoop(ints, 50) & 0xffff);
  const mixed = [{ p: 1, q: 2 }, { p: 'str', q: 'q' }, { p: 2.5, q: 1 }];
  let s1 = 0, s2 = 0;
  for (let r = 0; r < 40; r++) { s1 += lateLoop(mixed, 60); s2 += lateLoop(ints, 60); }
  check('late mixed', s1, 65240);
  check('late ints', s2, 90960);
}

// three levels inlined, the innermost deopting, the outer ones' dead locals past their reads
function lvl3(o) { let t, u, v; t = o.k * 2; if (o.k > 1e9) { u = 1; v = 2; } return t; }
function lvl2(o) { let p, q, r; p = lvl3(o) + 1; if (p > 1e9) { q = 1; r = 2; } return p; }
function lvl1(o) { let m, n2; m = lvl2(o) + 1; if (m > 1e9) n2 = 1; return m; }
function lvlLoop(os, n) { let s = 0; for (let i = 0; i < n; i++) { leave(i); s += lvl1(os[i % os.length]); } return s; }
{
  const os = [{ k: 1 }, { k: 2 }];
  let s = 0;
  for (let r = 0; r < 300; r++) s += lvlLoop(os, 40);
  check('levels ints', s, 300 * 40 * 5);
  const ms = [{ k: 1 }, { k: 0.5 }, { k: 'x' }];
  let t = 0;
  for (let r = 0; r < 30; r++) { const v = lvlLoop(ms, 30); t += typeof v === 'string' ? v.length : v; }
  check('levels mixed', typeof t, 'number');
  let want = 0;
  for (let r = 0; r < 30; r++) {
    let v = 0;
    for (let i = 0; i < 30; i++) { const k = ms[i % 3].k; v += (k * 2) + 1 + 1; }
    want += typeof v === 'string' ? v.length : v;
  }
  check('levels mixed value', t, want);
}

// a value stored into a register and used at once: property and element gets, copies, constants; branches
// whose arms store different registers and meet
function Pt(x, y) { this.x = x; this.y = y; }
function chain(o) { return o.next.next.v; }
function arms(o, c) { const v = c ? o.a : o.b; return v.x + (c ? 1 : 2); }
function elems(a, i) { const e = a[i]; return e.x; }
function armsLoop(n) {
  const o = { a: new Pt(1, 2), b: new Pt(10, 20), next: { next: { v: 7 } } };
  const arr = [new Pt(3, 4), new Pt(5, 6)];
  let s = 0;
  for (let i = 0; i < n; i++) s += chain(o) + arms(o, (i & 1) === 0) + elems(arr, i & 1);
  return s;
}
{
  let ok = true;
  for (let r = 0; r < 200; r++) if (armsLoop(50) !== 50 * 7 + 25 * 2 + 25 * 12 + 25 * 3 + 25 * 5) { ok = false; break; }
  check('arms', ok, true);
}

// a register stored, rax used for another value, then the register read again
function mix(o) { const v = o.a; const n = o.n + 1; return v.x + n; }
function mixLoop(os, k) { let s = 0; for (let i = 0; i < k; i++) s += mix(os[i & 1]); return s; }
{
  const os = [{ a: { x: 5 }, n: 1 }, { a: { x: 7 }, n: 2 }];
  let ok = true;
  for (let r = 0; r < 200; r++) if (mixLoop(os, 40) !== 20 * 7 + 20 * 10) { ok = false; break; }
  check('mix', ok, true);
}
// two ways into a block: a store falling through, a jump with something else in rax
function merge(o) { let v = o.a; if (o.flag) v = o.b; return v.x; }
function mergeLoop(os, k) { let s = 0; for (let i = 0; i < k; i++) s += merge(os[i % 3]); return s; }
{
  const A = { x: 1 }, B = { x: 100 };
  const os = [{ a: A, b: B, flag: true }, { a: A, b: B, flag: false }, { a: A, b: B, flag: 0 }];
  let ok = true;
  for (let r = 0; r < 200; r++) if (mergeLoop(os, 30) !== 10 * 100 + 20 * 1) { ok = false; break; }
  check('merge', ok, true);
}
// the same, the value leaving unchecked as the callee's result
function mix2(o) { const v = o.a; o.m = o.n + 1; return v; }
function merge2(o) { let v = o.a; if (o.flag) v = o.b; return v; }
function idLoop(os, k, A, B) {
  let c = 0;
  for (let i = 0; i < k; i++) { const o = os[i % 3]; if (mix2(o) === A) c++; if (merge2(o) === (o.flag ? B : A)) c += 100; }
  return c;
}
{
  const A = { x: 1 }, B = { x: 2 };
  const os = [{ a: A, b: B, flag: true, n: 1, m: 0 }, { a: A, b: B, flag: false, n: 2, m: 0 }, { a: A, b: B, flag: 0, n: 3, m: 0 }];
  let ok = true;
  for (let r = 0; r < 200; r++) if (idLoop(os, 30, A, B) !== 30 * 101) { ok = false; check('identity round ' + r, idLoop(os, 30, A, B), 30 * 101); break; }
  check('identity', ok, true);
  check('identity side', os[1].m, 3);
}

// a callee that allocates (a collection can come inside it: the region covers its registers, so its dead stores
// stay), its late locals never read, after the call that leaves objects past the region's registers
function alloc(o, k) { let a, b, c, d, e; a = o.p; b = 's' + k; if (k > 1e9) { c = 1; d = 2; e = 3; } return a + b.length; }
function allocLoop(os, n) { let s = 0; for (let i = 0; i < n; i++) { s += leave(i) & 1; s += alloc(os[i & 1], i); } return s; }
{
  const os = [{ p: 1 }, { p: 2 }];
  let s = 0;
  for (let r = 0; r < 300; r++) s += allocLoop(os, 20);
  let w = 0;
  for (let i = 0; i < 20; i++) w += ((5 * i + 1 + 2 + 2 + (i + 1) + (i + 1) + ('k' + i).length + 3 + 1) & 1) + (i & 1) + 1 + ('s' + i).length;
  check('alloc', s, 300 * w);
}

// a sloppy method's this: an object the receiver's own property get checked; boxed primitives through call
function Box(v) { this.v = v; }
Box.prototype.get = function () { return this.v; };
Box.prototype.kind = function () { return typeof this; };
Object.prototype.whoAmI = function () { return typeof this; };
function viaProp(b) { const v = b.v; return v + b.get(); }
function viaCall(f, t) { return f.call(t); }
function kinds(xs, n) {
  let out = '';
  for (let i = 0; i < n; i++) out += xs[i % xs.length].whoAmI()[0];
  return out;
}
{
  let s = 0;
  const bs = [new Box(1), new Box(2)];
  for (let i = 0; i < 3000; i++) s += viaProp(bs[i & 1]);
  check('this via prop', s, 1500 * 2 + 1500 * 4);
  let k = '';
  for (let i = 0; i < 300; i++) k = viaCall(Box.prototype.kind, i % 2 ? 5 : new Box(0));
  check('this via call', k, 'object');
  let ks = '';
  for (let r = 0; r < 100; r++) ks = kinds([new Box(1), 5, 'x', true, {}], 10);
  check('this kinds', ks, 'oooooooooo');
}

// deep recursion through a function whose callees are inlined, to the stack's end and back
function inner1(o) { return o.d + 1; }
function inner2(o) { return inner1(o) + 1; }
function rec(o, n) { if (n === 0) return 0; return inner2(o) + rec(o, n - 1); }
{
  const o = { d: 1 };
  let s = 0;
  for (let i = 0; i < 200; i++) s += rec(o, 20);
  check('rec warm', s, 200 * 60);
  let depth = 0;
  try { rec(o, 1e6); } catch (e) { depth = e instanceof RangeError ? 1 : 2; }
  check('rec overflow', depth, 1);
  check('rec after', rec(o, 50), 150);
}

console.log(bad === 0 ? 'ok' : 'FAILED ' + bad);
