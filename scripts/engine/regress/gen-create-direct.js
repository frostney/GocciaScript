// Generator functions called hot from compiled code: plain, sloppy (this the global object) and method generators,
// fewer and more arguments than parameters, a generator with many registers and one with try/finally, a prototype
// property replaced (an object, then a primitive: %GeneratorPrototype%), a property added to the function (a new
// shape), generators the direct path leaves to the general call (a rest parameter, arguments, a default and a
// destructured parameter, an async generator), the same as strict generators (made by the call stub itself), and
// enough live garbage per round that collections fall between a generator's two cells.
let bad = 0, nchecks = 0;
function check(label, got, want) {
  nchecks++;
  if (got !== want) { bad++; if (bad < 10) console.log("bad " + label + " got " + String(got) + " want " + String(want)); }
}
function* plain(a, b) { yield a; yield b; return a + b; }
function* sloppyThis() { yield this === globalThis; }
const host = {
  base: 10,
  *items(n) { for (let i = 0; i < n; i++) yield this.base + i; },
};
function* wide(a) {
  let x0 = a, x1 = a + 1, x2 = a + 2, x3 = a + 3, x4 = a + 4, x5 = a + 5, x6 = a + 6, x7 = a + 7, x8 = a + 8,
    x9 = a + 9, x10 = a + 10, x11 = a + 11, x12 = a + 12, x13 = a + 13, x14 = a + 14, x15 = a + 15, x16 = a + 16,
    x17 = a + 17, x18 = a + 18, x19 = a + 19, x20 = a + 20, x21 = a + 21, x22 = a + 22, x23 = a + 23;
  yield x0 + x1 + x2 + x3 + x4 + x5 + x6 + x7 + x8 + x9 + x10 + x11;
  yield x12 + x13 + x14 + x15 + x16 + x17 + x18 + x19 + x20 + x21 + x22 + x23;
}
let finals = 0;
function* guarded(n) { try { yield n; yield n + 1; } finally { finals++; } }
function* swapped() { yield 1; }
const protoA = Object.create(Object.getPrototypeOf(swapped.prototype));
protoA.tag = "A";
function* tagged() { yield 2; }
const GEN_PROTO = Object.getPrototypeOf(plain.prototype);
function* rest(...xs) { yield xs.length; yield xs[0]; }
function* args() { yield arguments.length; }
function* defaults(a, b = a * 2) { yield b; }
function* destructured({ x, y }) { yield x - y; }
async function* agen(n) { yield n; }
function* splain(a, b) { "use strict"; yield a; yield b; return a + b; }
function* sthis() { "use strict"; yield this; }
class Box {
  constructor(base) { this.base = base; }
  *items(n) { for (let i = 0; i < n; i++) yield this.base + i; }
}
const box = new Box(20);
function* swide(a) {
  "use strict";
  let x0 = a, x1 = a + 1, x2 = a + 2, x3 = a + 3, x4 = a + 4, x5 = a + 5, x6 = a + 6, x7 = a + 7, x8 = a + 8,
    x9 = a + 9, x10 = a + 10, x11 = a + 11, x12 = a + 12, x13 = a + 13, x14 = a + 14, x15 = a + 15, x16 = a + 16,
    x17 = a + 17, x18 = a + 18, x19 = a + 19, x20 = a + 20, x21 = a + 21, x22 = a + 22, x23 = a + 23;
  yield x0 + x1 + x2 + x3 + x4 + x5 + x6 + x7 + x8 + x9 + x10 + x11;
  yield x12 + x13 + x14 + x15 + x16 + x17 + x18 + x19 + x20 + x21 + x22 + x23;
}
let sfinals = 0;
function* sguarded(n) { "use strict"; try { yield n; yield n + 1; } finally { sfinals++; } }
function* sswapped() { "use strict"; yield 3; }
function* stagged() { "use strict"; yield 4; }
let asyncSeen = 0;
const pending = [];
function sum(it) { let s = 0; for (const v of it) s += v; return s; }
let junk = [];
function round(r) {
  for (let k = 0; k < 30; k++) junk.push({ k, s: "x" + k });
  if (junk.length > 3000) junk = [];
  const p = plain(r, 2);
  check("plain 1", p.next().value, r);
  check("plain 2", p.next().value, 2);
  const last = p.next();
  check("plain ret", last.value, r + 2);
  check("plain done", last.done, true);
  check("plain few", Number.isNaN(sum(plain(r))), true);
  const q = plain(r, 3, 99, 100);
  q.next(); check("plain many", q.next().value, 3);
  check("sloppy this", sloppyThis().next().value, true);
  check("method", sum(host.items(3)), 33);
  const w = wide(r);
  check("wide 1", w.next().value, 12 * r + 66);
  check("wide 2", w.next().value, 12 * r + 210);
  const g = guarded(r);
  g.next();
  g.return(0);
  check("proto plain", Object.getPrototypeOf(p) === plain.prototype, true);
  const s = swapped();
  const want = typeof swapped.prototype === "object" ? swapped.prototype : GEN_PROTO;
  check("swapped proto", Object.getPrototypeOf(s) === want, true);
  check("swapped tag", s.tag, want === protoA ? "A" : undefined);
  check("swapped value", s.next().value, 1);
  const t = tagged();
  check("tagged proto", Object.getPrototypeOf(t) === tagged.prototype, true);
  check("tagged value", t.next().value, 2);
  const rs = rest(r, 1, 2);
  check("rest len", rs.next().value, 3);
  check("rest first", rs.next().value, r);
  check("args", args(1, 2, 3, 4).next().value, 4);
  check("defaults", defaults(r).next().value, 2 * r);
  check("defaults given", defaults(r, 5).next().value, 5);
  check("destructured", destructured({ x: r, y: 1 }).next().value, r - 1);
  const sp = splain(r, 2);
  check("strict 1", sp.next().value, r);
  check("strict 2", sp.next().value, 2);
  check("strict ret", sp.next().value, r + 2);
  check("strict few", Number.isNaN(sum(splain(r))), true);
  const sq = splain(r, 3, 99, 100);
  sq.next(); check("strict many", sq.next().value, 3);
  check("strict this", sthis().next().value, undefined);
  check("strict this call", sthis.call(box).next().value, box);
  check("class method", sum(box.items(3)), 63);
  const sw = swide(r);
  check("strict wide 1", sw.next().value, 12 * r + 66);
  check("strict wide 2", sw.next().value, 12 * r + 210);
  const sg = sguarded(r);
  check("strict guarded", sg.next().value, r);
  sg.return(0);
  check("strict proto", Object.getPrototypeOf(sp) === splain.prototype, true);
  const ss = sswapped();
  const swant = sswapped.prototype !== null && typeof sswapped.prototype === "object" ? sswapped.prototype : GEN_PROTO;
  check("strict swapped proto", Object.getPrototypeOf(ss) === swant, true);
  check("strict swapped tag", ss.tag, swant === protoA ? "A" : undefined);
  check("strict swapped value", ss.next().value, 3);
  const st = stagged();
  check("strict tagged proto", Object.getPrototypeOf(st) === stagged.prototype, true);
  check("strict tagged value", st.next().value, 4);
  pending.push(agen(r).next().then(v => { if (v.value === r) asyncSeen++; }));
}
for (let r = 0; r < 6000; r++) {
  if (r === 2000) { swapped.prototype = protoA; sswapped.prototype = protoA; }
  if (r === 3000) { swapped.prototype = 7; sswapped.prototype = null; }
  if (r === 3500) { tagged.extra = 1; stagged.extra = 1; }
  if (r === 4000) { swapped.prototype = protoA; sswapped.prototype = protoA; }
  round(r);
}
check("finals", finals, 6000);
check("strict finals", sfinals, 6000);
Promise.all(pending).then(() => {
  check("async generators", asyncSeen, 6000);
  console.log("checks " + nchecks);
  console.log(bad === 0 ? "ok" : "FAILED " + bad);
});
