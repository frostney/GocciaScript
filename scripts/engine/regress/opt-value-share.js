// the optimizing tier treats registers with one value number as one value: what a property get or store learns
// about its receiver's shape holds for each of them (a field initializer's this and its constructor's), and a
// register read as a number takes a number already unboxed for another of them. Each case here makes that wrong
// if it reaches a register with another value: a receiver read after another object's property, a number read
// after another's, and adds after a field initializer whose guarded read leaves the region part way. (A captured
// register is left out of both; nothing here can reach one: inlined code has no upvalue store, and the embedded
// call that can write one renews every value number.)
// Every result is checked against a reference computed without the function under test
let bad = 0;
function check(what, got, want) { if (!Object.is(got, want)) { bad++; if (bad < 20) console.log('FAIL', what, got, want); } }

// another object's receiver: b holds objects of a's shape, then of a shape with y in x's slot
function unrel(objs, n) {
  let s = 0;
  for (let i = 0; i < n; i++) { const a = objs[0]; const b = objs[1 + (i & 1)]; s += a.x; s += b.y; }
  return s;
}
const SameA = [{ x: 1, y: 2 }, { x: 3, y: 4 }, { x: 5, y: 6 }];
const Other = [{ x: 1, y: 2 }, { y: 40, x: 30 }, { y: 60, x: 50 }];
for (let r = 0; r < 40; r++) {
  const objs = r < 25 ? SameA : Other;
  check('unrel ' + r, unrel(objs, 2000), 2000 + (r < 25 ? 1000 * 4 + 1000 * 6 : 1000 * 40 + 1000 * 60));
}

// another number: two properties read and unboxed in one block
function nums(arr, n) {
  let s = 0;
  for (let i = 0; i < n; i++) { const o = arr[i & 1]; const a = o.v * 1.5; const b = o.w; const c = o.v; s += a + b * 2 + c; }
  return s;
}
const NA = [{ v: 2.5, w: 0.25 }, { v: 4.5, w: 1.25 }];
for (let r = 0; r < 30; r++) check('nums ' + r, nums(NA, 2000), 1000 * (2.5 * 1.5 + 0.5 + 2.5) + 1000 * (4.5 * 1.5 + 2.5 + 4.5));

// a constructed object's fields, added after its field initializer's (whose guarded read of a global leaves the
// region part way once the global's shape changes)
const G = { v: 2 };
class Q { a = 1; b = G.v + 1; c = 3; }
function build(n) {
  let s = 0;
  for (let i = 0; i < n; i++) { const q = new Q(); q.d = i; q.e = 2; s += q.a + q.b + q.c + q.d + q.e + Object.keys(q).length; }
  return s;
}
for (let r = 0; r < 40; r++) {
  if (r === 25) G.v = 12;
  if (r === 30) G.w = 1;
  check('build ' + r, build(2000), 2000 * (1 + (r < 25 ? 3 : 13) + 3 + 2 + 5) + 1999 * 1000);
}

console.log(bad === 0 ? 'ok' : 'FAILED ' + bad);
if (bad) throw new Error('opt-value-share: ' + bad + ' failures');
