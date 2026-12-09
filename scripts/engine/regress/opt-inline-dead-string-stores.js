// optimized regions with inlined callees: a string constant or a folded typeof's string stored into a register that
// no code reads after it (a switch's case labels compared with a typeof the region already knows) is left out, like
// an undefined store; one read later (a local's first value, kept on some paths) stays. An exit from the callee
// stores undefined into the registers left out, because the interpreter's frames made there are scanned by the
// collector (run it with a small nursery and --gc-verify)
let bad = 0;
function check(what, got, want) { if (!Object.is(got, want)) { bad++; console.log('FAIL', what, got, want); } }

// a string constant read later on some paths: its store stays
function label(k) { let s = 'small'; if (k > 5) s = 'big'; return s; }
function kindOf(x) { const t = typeof x; return t; }
function labelLoop(n) {
  let out = '';
  for (let i = 0; i < n; i++) out += label(i & 7)[0] + kindOf(i)[0];
  return out;
}
{
  let ok = true;
  const want = 'snsnsnsnsnsnbnbn'.repeat(5);
  for (let r = 0; r < 80; r++) if (labelLoop(40) !== want) { ok = false; check('label round ' + r, labelLoop(40), want); break; }
  check('label', ok, true);
}

// a switch over a typeof the region knows: its case labels' stores are dead
function hashOf(key) {
  switch (typeof key) {
    case 'string': return key.length;
    case 'boolean': return key ? 1 : 0;
    case 'number': return key & 0xff;
    default: return -1;
  }
}
function hashLoop(n) { let s = 0; for (let i = 0; i < n; i++) s += hashOf(i * 3); return s; }
{
  let w = 0;
  for (let i = 0; i < 50; i++) w += (i * 3) & 0xff;
  let ok = true;
  for (let r = 0; r < 100; r++) if (hashLoop(50) !== w) { ok = false; check('hash round ' + r, hashLoop(50), w); break; }
  check('hash', ok, true);
}

// a callee whose dead string stores, in registers past the region's own, come before an exit (an array where ints
// were). The region's first call, not inlined (arguments: never inlined), leaves objects in those registers; the
// loop's allocations then collect them (run it with a 16 KB nursery), and the exit's frame takes the registers: an
// exit that left one holding its old pointer has the next collection, in the array's toString, scan a freed object
function leave(n) {
  const a = { v: n }, b = { v: n + 1 }, c = [n, n], d = { w: a }, e = { x: b }, f = [c, d], g = [a, b, c],
    h = { e }, j = { f }, k = { g }, l = [h, j, k], m = { l }, p = [m], q = { p }, r = [q], s = { r }, t = [s],
    u = { t }, w = [u], x = { w }, y = [x], z = { y };
  return a.v + b.v + c[1] + d.w.v + e.x.v + f.length + g.length + h.e.x.v + j.f.length + k.g.length + l.length +
    m.l.length + p.length + q.p.length + r.length + s.r.length + t.length + u.t.length + w.length + x.w.length +
    y.length + z.y.length + arguments.length;
}
function late(o, k) {
  let c0 = 'c0', c1 = 'c1', c2 = 'c2', c3 = 'c3', c4 = 'c4', c5 = 'c5', c6 = 'c6', c7 = 'c7', c8 = 'c8', c9 = 'c9',
    c10 = 'c10', c11 = 'c11', c12 = 'c12', c13 = 'c13', c14 = 'c14', c15 = 'c15';
  switch (typeof k) { case 'string': c0 = 'x'; break; case 'object': c1 = 'y'; break; }
  const t = o.p;
  const u = t + k;
  if (k > 1e9) { c0 = 1; c1 = 1; c2 = 1; c3 = 1; c4 = 1; c5 = 1; c6 = 1; c7 = 1; c8 = 1; c9 = 1; c10 = 1; c11 = 1;
    c12 = 1; c13 = 1; c14 = 1; c15 = 1; }
  return u + o.q;
}
function lateLoop(objs) {
  let s = 0, junk = null;
  for (let i = 0; i < objs.length; i++) {
    if (i === 0) s += leave(i) & 7;
    else junk = { a: i, b: [i, i] };
    const v = late(objs[i], i);
    s += typeof v === 'number' ? v : v.length;
  }
  return s + (junk === null ? 0 : junk.b.length);
}
{
  const ints = [];
  for (let i = 0; i < 300; i++) ints.push({ p: i & 3, q: 2 });
  let s2 = 0;
  for (let r = 0; r < 100; r++) s2 += lateLoop(ints);
  const big = [];
  for (let i = 0; i < 3000; i++) big.push(i);
  const mixed = ints.slice(0, 299);
  mixed.push({ p: big, q: 'q' });
  let s1 = 0;
  for (let r = 0; r < 5; r++) s1 += lateLoop(mixed);
  const value = (o, i) => { const x = o.p + i + o.q; return typeof x === 'number' ? x : x.length; };
  let w1 = 0, w2 = 0;
  for (let i = 0; i < 300; i++) {
    const lv = i === 0 ? leave(0) & 7 : 0;
    w1 += lv + value(mixed[i], i);
    w2 += lv + value(ints[i], i);
  }
  check('late mixed', s1, 5 * (w1 + 2));
  check('late ints', s2, 100 * (w2 + 2));
}

console.log(bad === 0 ? 'ok' : 'FAILED ' + bad);
