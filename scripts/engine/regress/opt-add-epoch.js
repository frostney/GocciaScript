// the optimizing tier checks a run of property adds on one object with one comparison of the prototype epoch
// (Goccia.Core's ProtoEpoch, bumped when a prototype gains an accessor, a read-only property or a new prototype)
// instead of each add's cached transition. Each case here gives a prototype a setter for a property the adds write
// part way through the runs: between runs, from a call between two adds of one object, from a call at the end of
// a loop's body whose next iteration adds again, from a call on one arm of a branch before an add after the join,
// and through a replaced prototype. Class fields are defined, not
// set, so a prototype's setter for one changes nothing.
// Every result is checked against a reference computed without the function under test
let bad = 0;
function check(what, got, want) { if (!Object.is(got, want)) { bad++; if (bad < 20) console.log('FAIL', what, got, want); } }
let hits = 0;

// a setter installed between runs, then deleted again
function Pt(x, y, z) { this.x = x; this.y = y; this.z = z; }
function points(n) { let s = 0; for (let i = 0; i < n; i++) { const p = new Pt(i, 2 * i, 3 * i); s += p.x + p.y + p.z; } return s; }
for (let r = 0; r < 40; r++) {
  if (r === 20) Object.defineProperty(Pt.prototype, 'z', { set(v) { hits++; }, get() { return 5; }, configurable: true });
  if (r === 30) delete Pt.prototype.z;
  hits = 0;
  const on = r >= 20 && r < 30;
  check('between runs ' + r, points(2000), on ? 2000 * 1999 / 2 * 3 + 2000 * 5 : 2000 * 1999 / 2 * 6);
  check('between runs hits ' + r, hits, on ? 2000 : 0);
}

// a setter installed by a call between two adds of one object
let armAt = -1;
function Q(a) {}
function hook(i) { if (i === armAt) Object.defineProperty(Q.prototype, 'b', { set(v) { hits++; }, get() { return -1; }, configurable: true }); }
function Two(a, i) { this.a = a; hook(i); this.b = a; }
Two.prototype = Q.prototype;
function twos(n) { let s = 0; for (let i = 0; i < n; i++) { const o = new Two(i, i); s += o.a + o.b; } return s; }
for (let r = 0; r < 40; r++) {
  armAt = r === 20 || r === 32 ? 1500 : -1;
  hits = 0;
  const got = twos(3000);
  const armed = r === 20 || r === 32;
  const want = armed ? 3000 * 2999 / 2 + 1500 * 1499 / 2 + 1500 * -1 : 3000 * 2999;
  check('between adds ' + r, got, want);
  check('between adds hits ' + r, hits, armed ? 1500 : 0);
  if (armed) delete Q.prototype.b;
}

// a setter installed by a call at the end of a loop's body: the next iteration's adds see it
function Lp() {}
function hookLoop(i) { if (i === armAt) Object.defineProperty(Lp.prototype, 'v', { set(v) { hits++; }, get() { return 0; }, configurable: true }); }
function loops(n) {
  const first = new Lp(); first.u = 1;
  let s = first.u;
  for (let i = 0; i < n; i++) { const o = new Lp(); o.u = i; o.v = i; s += o.u + o.v; hookLoop(i); }
  return s;
}
for (let r = 0; r < 40; r++) {
  armAt = r === 20 || r === 33 ? 1000 : -1;
  hits = 0;
  const armed = armAt >= 0;
  const want = 1 + (armed ? 3000 * 2999 / 2 + 1001 * 1000 / 2 : 3000 * 2999);
  check('loop ' + r, loops(3000), want);
  check('loop hits ' + r, hits, armed ? 1999 : 0);
  if (armed) delete Lp.prototype.v;
}

// a setter installed by a call on one arm of a branch after that arm's add: the add after the join follows either
// arm, the call on either arm of one test (the other arm's add checked just before the join when it is laid out last)
function Br() {}
function hookBr(i) { if (i === armAt) Object.defineProperty(Br.prototype, 'b', { set(v) { hits++; }, get() { return -1; }, configurable: true }); }
function brA(i) { const p = new Br(); p.a = i; if (i & 1) { p.c = i; } else { p.c = -i; hookBr(i); } p.b = i; return p.b; }
function brB(i) { const p = new Br(); p.a = i; if (i & 1) { p.c = -i; hookBr(i); } else { p.c = i; } p.b = i; return p.b; }
function loopA(n) { let s = 0; for (let i = 0; i < n; i++) s += brA(i); return s; }
function loopB(n) { let s = 0; for (let i = 0; i < n; i++) s += brB(i); return s; }
// (one loop's runs after the other's: the epoch each compiled with changes only at its own arming; brA's call is on
// its even arm, brB's on its odd one)
for (let r = 0; r < 40; r++) {
  const armed = r === 20 || r === 31;
  armAt = armed ? 1500 : -1;
  hits = 0;
  check('branch A ' + r, loopA(3000), armed ? 1500 * 1499 / 2 - 1500 : 3000 * 2999 / 2);
  check('branch A hits ' + r, hits, armed ? 1500 : 0);
  if (armed) delete Br.prototype.b;
}
for (let r = 0; r < 40; r++) {
  const armed = r === 20 || r === 31;
  armAt = armed ? 1501 : -1;
  hits = 0;
  check('branch B ' + r, loopB(3000), armed ? 1501 * 1500 / 2 - 1499 : 3000 * 2999 / 2);
  check('branch B hits ' + r, hits, armed ? 1499 : 0);
  if (armed) delete Br.prototype.b;
}

// a prototype replaced by one with a setter
function Rp(a) { this.a = a; this.c = a + 1; }
function reps(n) { let s = 0; for (let i = 0; i < n; i++) { const o = new Rp(i); s += o.a + o.c; } return s; }
const plainProto = Object.getPrototypeOf(Rp.prototype);
const setterProto = { set c(v) { hits++; }, get c() { return 100; } };
for (let r = 0; r < 40; r++) {
  if (r === 20) Object.setPrototypeOf(Rp.prototype, setterProto);
  if (r === 30) Object.setPrototypeOf(Rp.prototype, plainProto);
  hits = 0;
  const on = r >= 20 && r < 30;
  check('replaced ' + r, reps(2000), on ? 2000 * 1999 / 2 + 2000 * 100 : 2000 * 1999 + 2000);
  check('replaced hits ' + r, hits, on ? 2000 : 0);
}

// class fields are defined: a prototype's setter for one is not called
class Fd { f = 1; g = 2; h = 3; }
function fields(n) { let s = 0; for (let i = 0; i < n; i++) { const o = new Fd(); s += o.f + o.g + o.h; } return s; }
for (let r = 0; r < 40; r++) {
  if (r === 20) Object.defineProperty(Fd.prototype, 'g', { set(v) { hits++; }, get() { return 50; }, configurable: true });
  hits = 0;
  check('fields ' + r, fields(2000), 2000 * 6);
  check('fields hits ' + r, hits, 0);
}

console.log(bad === 0 ? 'ok' : 'FAILED ' + bad);
if (bad) throw new Error('opt-add-epoch: ' + bad + ' failures');
