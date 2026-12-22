// goccia-flags: --gc-stress
// an inlined call's guard compares the callee with the one closure it was when the region was compiled (a weak cell
// the collector updates when the closure moves out of the nursery and clears when it dies); another closure of the
// same function (other captured values) fails the guard, and the next compilation checks the function instead; new
// closures of other functions made where a moved or dead one was (a small nursery under GOCCIA_NURSERY_KB, many
// collections) never pass for it
let bad = 0;
function check(what, got, want) { if (!Object.is(got, want)) { bad++; console.log('FAIL', what, got, want); } }

// closures of one function, each with its own captured value
function adder(k) { return function (x) { return x + k; }; }
function viaSite(f, n) { let s = 0; for (let i = 0; i < n; i++) s += f(i); return s; }
{
  const a1 = adder(1), a2 = adder(1000);
  let w = 0;
  for (let r = 0; r < 300; r++) w = viaSite(a1, 50);
  check('one closure', w, 1225 + 50);
  check('another closure', viaSite(a2, 50), 1225 + 50000);
  let m = 0;
  for (let r = 0; r < 100; r++) m += viaSite(r & 1 ? a1 : a2, 10);
  check('alternating', m, 50 * (45 + 10) + 50 * (45 + 10000));
}

// methods: the prototype's method replaced by another function, and by another closure of the same function
function Counter(v) { this.v = v; }
function mkGet(d) { return function () { return this.v + d; }; }
Counter.prototype.get = mkGet(0);
function sumGets(cs, n) { let s = 0; for (let i = 0; i < n; i++) s += cs[i & 3].get(); return s; }
{
  const cs = [new Counter(1), new Counter(2), new Counter(3), new Counter(4)];
  let w = 0;
  for (let r = 0; r < 300; r++) w = sumGets(cs, 40);
  check('method', w, 100);
  Counter.prototype.get = mkGet(10);
  check('method closure replaced', sumGets(cs, 40), 500);
  Counter.prototype.get = function () { return -this.v; };
  check('method function replaced', sumGets(cs, 40), -100);
}

// a young closure, the region compiled while it is in the nursery: a collection moves it, and the closure of another
// function made next can take the place it had (with --gc-stress a collection comes before every allocation, so
// both are the first cell of a fresh nursery); a site of its own each round (a failed guard turns a site's guard to
// the function's checks for good)
function tripler() { return function (x) { return x * 3; }; }
function negater() { return function (x) { return -x; }; }
function ms0(f, x) { return f(x); }
function ml0(f, n) { let s = 0; for (let i = 0; i < n; i++) s += ms0(f, i); return s; }
function ms1(f, x) { return f(x); }
function ml1(f, n) { let s = 0; for (let i = 0; i < n; i++) s += ms1(f, i); return s; }
function ms2(f, x) { return f(x); }
function ml2(f, n) { let s = 0; for (let i = 0; i < n; i++) s += ms2(f, i); return s; }
function ms3(f, x) { return f(x); }
function ml3(f, n) { let s = 0; for (let i = 0; i < n; i++) s += ms3(f, i); return s; }
function ms4(f, x) { return f(x); }
function ml4(f, n) { let s = 0; for (let i = 0; i < n; i++) s += ms4(f, i); return s; }
function ms5(f, x) { return f(x); }
function ml5(f, n) { let s = 0; for (let i = 0; i < n; i++) s += ms5(f, i); return s; }
function ms6(f, x) { return f(x); }
function ml6(f, n) { let s = 0; for (let i = 0; i < n; i++) s += ms6(f, i); return s; }
function ms7(f, x) { return f(x); }
function ml7(f, n) { let s = 0; for (let i = 0; i < n; i++) s += ms7(f, i); return s; }
const movedLoops = [ml0, ml1, ml2, ml3, ml4, ml5, ml6, ml7];
{
  let ok = true;
  for (let k = 0; k < movedLoops.length && ok; k++) {
    const loop = movedLoops[k];
    const t = tripler();
    let w = 0;
    for (let r = 0; r < 60; r++) w = loop(t, 30);
    if (w !== 3 * 435) { ok = false; check('young closure ' + k, w, 3 * 435); break; }
    const pad = { k };
    const g = negater();
    const got = loop(g, 3);
    if (got !== -3) { ok = false; check('moved closure ' + k, got, -3); }
    if (loop(t, 30) !== 3 * 435 || pad.k !== k) { ok = false; check('moved closure again ' + k, loop(t, 30), 3 * 435); }
  }
  check('moved closures', ok, true);
}

// a young closure that dies before the next collection: the closure of another function made next can take the
// place it had
function halver() { return function (x) { return x / 2; }; }
function squarer() { return function (x) { return x * x; }; }
function ds0(f, x) { return f(x); }
function dl0(f, n) { let s = 0; for (let i = 0; i < n; i++) s += ds0(f, i); return s; }
function ds1(f, x) { return f(x); }
function dl1(f, n) { let s = 0; for (let i = 0; i < n; i++) s += ds1(f, i); return s; }
function ds2(f, x) { return f(x); }
function dl2(f, n) { let s = 0; for (let i = 0; i < n; i++) s += ds2(f, i); return s; }
function ds3(f, x) { return f(x); }
function dl3(f, n) { let s = 0; for (let i = 0; i < n; i++) s += ds3(f, i); return s; }
function ds4(f, x) { return f(x); }
function dl4(f, n) { let s = 0; for (let i = 0; i < n; i++) s += ds4(f, i); return s; }
function ds5(f, x) { return f(x); }
function dl5(f, n) { let s = 0; for (let i = 0; i < n; i++) s += ds5(f, i); return s; }
function ds6(f, x) { return f(x); }
function dl6(f, n) { let s = 0; for (let i = 0; i < n; i++) s += ds6(f, i); return s; }
function ds7(f, x) { return f(x); }
function dl7(f, n) { let s = 0; for (let i = 0; i < n; i++) s += ds7(f, i); return s; }
const deadLoops = [dl0, dl1, dl2, dl3, dl4, dl5, dl6, dl7];
// the closure made and warmed in a frame of its own, so nothing still holds it once that frame returns
function warmDying(loop) {
  const h = halver();
  let w = 0;
  for (let r = 0; r < 60; r++) w = loop(h, 20);
  return w;
}
{
  let ok = true;
  for (let k = 0; k < deadLoops.length && ok; k++) {
    const loop = deadLoops[k];
    const w = warmDying(loop);
    if (w !== 95) { ok = false; check('dying closure ' + k, w, 95); break; }
    const q = squarer();
    const got = loop(q, 4);
    if (got !== 14) { ok = false; check('dead closure ' + k, got, 14); }
  }
  check('dead closures', ok, true);
}

console.log(bad === 0 ? 'ok' : 'FAILED ' + bad);
