// a loop of an optimized region that stores nothing checks some things on its first pass only (its for-of step's
// generator, the template of a callee it reads from its own closure); code that runs in it (a polymorphic call's
// generic call, a generator step that is not inlined) makes the next pass check them again. Checked against
// references computed with next() calls: a generic call that closes the loop's generator, a generator whose step
// changes the closure variable the loop calls, a loop whose callee's template differs between closures, and a loop
// that changes its callee itself
// (each loop below does a compare beside its add, so it compiles)
let bad = 0;
function check(what, got, want) { if (!Object.is(got, want)) { bad++; if (bad < 20) console.log('FAIL', what, got, want); } }

function* range(a, b) { for (let i = a; i < b; i++) yield i; }

// a loop calling cb, a different closure template per loop closure: three inlined, the fourth the generic call
function makeLoop(cb) {
  return function loop(g) {
    let s = 0, c = 0;
    for (const x of g) { s += x; if (cb(x, g)) c++; }
    return s * 1000 + c;
  };
}
const c1 = (x) => x > 3;
const c2 = (x) => x % 2 === 0;
const c3 = (x) => x < 7;
const c4 = (x, g) => { if (x === 4) g.return(); return x > 1; };
function refLoop(cb, n) {
  const g = range(0, n);
  let s = 0, c = 0;
  for (let r = g.next(); !r.done; r = g.next()) { s += r.value; if (cb(r.value, g)) c++; }
  return s * 1000 + c;
}
const loops = [makeLoop(c1), makeLoop(c2), makeLoop(c3), makeLoop(c4)];
const cbs = [c1, c2, c3, c4];
for (let r = 0; r < 6000; r++) {
  const k = r < 3000 ? r % 3 : r % 4;
  const n = 5 + (r % 11);
  check('generic ' + k + ' ' + r, loops[k](range(0, n)), refLoop(cbs[k], n));
}

// a generator whose step (not inlined: it stores to a closure variable) changes the callee the loop reads
function makeShared() {
  let cb = (x) => x + 1;
  const other = (x) => x * 10;
  function* gen(n) { for (let i = 0; i < n; i++) { if (i === 3) cb = other; yield i; } }
  function loop(g) {
    let s = 0, c = 0;
    for (const x of g) { s += cb(x); if (x > 3) c++; }
    return s * 1000 + c;
  }
  return { gen, loop };
}
function refShared(n) {
  let s = 0, c = 0;
  for (let i = 0; i < n; i++) { s += i < 3 ? i + 1 : i * 10; if (i > 3) c++; }
  return s * 1000 + c;
}
for (let r = 0; r < 3000; r++) {
  const m = makeShared();
  const n = 1 + (r % 12);
  check('shared ' + r, m.loop(m.gen(n)), refShared(n));
}

// every-style: one callee template, a closure per call (the guard checks the template only)
function refEvery(n) { for (let x = 2; x < n - 1; x++) if (n % x === 0) return false; return true; }
function every(pred) { return function everyFn(g) { for (const x of g) { if (!pred(x)) return false; } return true; }; }
for (let r = 0; r < 4000; r++) {
  const n = 2 + (r % 40);
  check('every ' + r, every((x) => n % x)(range(2, n - 1)), refEvery(n));
}

// a loop that stores to the closure variable it calls: no once bits for that callee
function makeSwap() {
  let f = (x) => x + 1;
  const h = (x) => x * 3;
  return function swapLoop(g) {
    let s = 0, c = 0;
    for (const x of g) { s += f(x); if (x === 4) f = h; if (x > 3) c++; }
    return s * 1000 + c;
  };
}
function refSwap(n) {
  let s = 0, c = 0;
  for (let i = 0; i < n; i++) { s += i <= 4 ? i + 1 : i * 3; if (i > 3) c++; }
  return s * 1000 + c;
}
for (let r = 0; r < 3000; r++) {
  const n = 1 + (r % 12);
  check('swap ' + r, makeSwap()(range(0, n)), refSwap(n));
}

console.log(bad === 0 ? 'ok' : 'bad ' + bad);
