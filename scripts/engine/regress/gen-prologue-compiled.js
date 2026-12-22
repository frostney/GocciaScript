// A generator whose parameters run code before its start (defaults, destructuring, a closure over a parameter, an
// arguments object) is made by its compiled prologue when compiled code calls it: the generator gets the function's
// prototype property (else the intrinsic), starts suspended, sees what the prologue computed, and a throw in the
// prologue reaches the caller at the call. Each case runs hot.
let bad = 0;
function check(label, got, want) {
  if (got !== want) { bad++; if (bad < 10) console.log("bad " + label + " got " + got + " want " + want); }
}
function* range(lo, hi, step = 1) { for (let i = lo; i < hi; i += step) yield i; }
function* pair({ a, b }, [c, d] = [3, 4]) { yield a + b + c + d; }
function* closure(a, f = () => a) { a++; yield f(); yield a; }
function* chained(a, b = a * 2, c = b + 1) { yield a + b + c; }
function* args(a = 1) { yield arguments.length; yield a; }
const obj = { v: 7, *m(x = this.v) { yield x; } };
let started = 0;
function* lazy(n = (started++, 5)) { yield n; }
function* throwing(a = (() => { throw new RangeError("prologue"); })()) { yield a; }
function* tdz(a = b, b = 1) { yield a; }
function sumRange(n) { let s = 0; for (const x of range(0, n)) s += x; return s; }
for (let round = 0; round < 3000; round++) {
  const n = round % 13;
  check("range", sumRange(n), n * (n - 1) / 2);
  let s2 = 0; for (const x of range(0, 20, 5)) s2 += x; check("range step", s2, 30);
  check("pair", pair({ a: 1, b: 2 }).next().value, 10);
  check("pair given", pair({ a: 1, b: 2 }, [10, 20]).next().value, 33);
  const c = closure(round);
  check("closure", c.next().value, round + 1); check("closure a", c.next().value, round + 1);
  check("chained", chained(round).next().value, round + 2 * round + 2 * round + 1);
  const g = args(); check("arguments length", g.next().value, 0); check("arguments default", g.next().value, 1);
  check("arguments given", args(9, 8).next().value, 2);
  check("method this", obj.m().next().value, 7);
  const before = started; const l = lazy();
  check("prologue runs at the call", started, before + 1);
  check("starts suspended", l.next().value, 5);
  try { throwing(); check("throwing", "no throw", "RangeError"); } catch (e) { check("throwing", e instanceof RangeError, true); }
  try { tdz(); check("tdz", "no throw", "ReferenceError"); } catch (e) { check("tdz", e instanceof ReferenceError, true); }
  const r = range(0, 3); check("fresh return", r.return(42).value, 42); check("after return", r.next().done, true);
  check("proto", Object.getPrototypeOf(range(0, 1)), range.prototype);
}
// the prototype property replaced, then not an object
const custom = Object.create(range.prototype); custom.tag = "custom"; range.prototype = custom;
for (let i = 0; i < 500; i++) { check("custom proto", Object.getPrototypeOf(range(0, 1)), custom); check("custom tag", range(0, 1).tag, "custom"); }
range.prototype = 5;
const GenProto = Object.getPrototypeOf(function* () {}).prototype;
for (let i = 0; i < 500; i++) { check("intrinsic proto", Object.getPrototypeOf(range(0, 1)), GenProto); check("still runs", sumRange(4), 6); }
console.log(bad === 0 ? "ok" : "bad " + bad);
