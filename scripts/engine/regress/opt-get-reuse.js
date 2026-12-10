// the optimizing tier reads a property once and gives later reads of the same receiver (by value number) and key
// the value the first read left, until a store of that key, a call it does not inline or a join whose
// predecessors disagree. Each case here changes the property between two reads: through another register holding
// the same object, through an inlined call's store, through a call the region does not inline, on one arm of a
// branch, in a loop's previous iteration, by a computed key, and by delete; and one reads the same key of two
// different objects.
// Every result is checked against a reference computed without the function under test
let bad = 0;
function check(what, got, want) { if (!Object.is(got, want)) { bad++; if (bad < 20) console.log('FAIL', what, got, want); } }
function O(f) { this.f = f; this.g = 0; }

// a store of the key through another register holding the same object (or another object)
function alias(o, p, n) { let s = 0; for (let i = 0; i < n; i++) { const x = o.f; p.f = i; const y = o.f; s += y - x; } return s; }
for (let r = 0; r < 30; r++) {
  const o = new O(0), q = new O(0);
  check('alias same ' + r, alias(o, o, 2000), 1999);
  check('alias other ' + r, alias(o, q, 2000), 0);
}

// an inlined call's store
function bump(o) { o.f = o.f + 1; }
function inlined(o, n) { let s = 0; for (let i = 0; i < n; i++) { const x = o.f; bump(o); s += o.f - x; } return s; }
for (let r = 0; r < 30; r++) check('inlined call ' + r, inlined(new O(5), 2000), 2000);

// a call the region does not inline (a native one)
function nativeCall(o, n) { let s = 0; for (let i = 0; i < n; i++) { const x = o.f; Reflect.set(o, 'f', x + 2); s += o.f - x; } return s; }
for (let r = 0; r < 30; r++) check('native call ' + r, nativeCall(new O(1), 2000), 4000);

// a store on one arm of a branch, the read after the join: an object (a number's register takes a phi there), the
// store on either arm of one test
function armA(o, n) { let s = 0; for (let i = 0; i < n; i++) { const x = o.f; if (i & 1) { o.g = i; } else { o.f = { v: x.v + 1 }; } s += o.f.v - x.v; } return s; }
function armB(o, n) { let s = 0; for (let i = 0; i < n; i++) { const x = o.f; if (i & 1) { o.f = { v: x.v + 1 }; } else { o.g = i; } s += o.f.v - x.v; } return s; }
for (let r = 0; r < 30; r++) {
  check('branch A ' + r, armA(new O({ v: 0 }), 2000), 1000);
  check('branch B ' + r, armB(new O({ v: 0 }), 2000), 1000);
}

// a store in the loop's previous iteration: the read before the loop does not serve the one inside
function loopBack(o, n) { let s = o.f; for (let i = 0; i < n; i++) { const y = o.f; o.f = y + 1; s += y; } return s; }
for (let r = 0; r < 30; r++) check('loop ' + r, loopBack(new O(0), 2000), 2000 * 1999 / 2);

// a computed key's store and a delete
function computed(o, k, n) { let s = 0; for (let i = 0; i < n; i++) { const x = o.f; o[k] = x + 3; s += o.f - x; } return s; }
function deleted(n) { let s = 0; for (let i = 0; i < n; i++) { const o = new O(i); const x = o.f; delete o.f; const y = o.f; s += x + (y === undefined ? 1 : 1000000); } return s; }
for (let r = 0; r < 30; r++) {
  check('computed ' + r, computed(new O(0), 'f', 2000), 6000);
  check('delete ' + r, deleted(2000), 2000 * 1999 / 2 + 2000);
}

// the same key of two objects, the register rebound between the reads
function rebind(a, b, n) { let s = 0; for (let i = 0; i < n; i++) { let t = a; const x = t.f; t = b; const y = t.f; s += y - x; } return s; }
for (let r = 0; r < 30; r++) check('rebind ' + r, rebind(new O(1), new O(10), 2000), 18000);

console.log(bad === 0 ? 'ok' : 'FAILED ' + bad);
if (bad) throw new Error('opt-get-reuse: ' + bad + ' failures');
