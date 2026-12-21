// a for-of loop's region: its step (opIterNext) runs as the baseline's code inside the optimized region, and the
// step's done jump leaves the region at the loop's end with the frame as the step found it. A template with a
// for-of has handlers (the iterator's close), so a throw from code the region runs reaches them with the frame in
// VStack: what a catch reads must be current there. The callbacks are arrows the region inlines, each call site
// seeing several closures of one arrow
let bad = 0;
function check(what, got, want) { if (!Object.is(got, want)) { bad++; console.log('FAIL', what, got, want); } }

function* range(s, e) { for (let i = s; i < e; i++) yield i; }

// the sum and the count live after the loop: the done exit writes them back
function sumOf(it) {
  let s = 0, c = 0;
  for (const v of it) { s += v; c++; }
  return s * 1000 + c;
}
{
  let w = 0;
  for (let r = 0; r < 400; r++) w = sumOf(range(0, 50)) + sumOf([1, 2, 3, 4, 5]);
  check('sum over a generator and an array', w, 1225 * 1000 + 50 + 15 * 1000 + 5);
}

// every: a return in the body closes the iterator; the predicate is an arrow with its own captured n
function every(pred) {
  return function everyFn(data) {
    let i = 0;
    for (const d of data) if (!pred(d, i++)) return false;
    return true;
  };
}
const isPrime = n => every(x => n % x)(range(2, n - 1));
{
  let primes = 0;
  for (let n = 4; n < 900; n++) if (isPrime(n)) primes++;
  check('primes below 900', primes, 152);
}

// filter as a generator: most steps do not yield, the predicate inlined
function filter(fn) {
  return function filterFn(data) {
    return {
      *[Symbol.iterator]() {
        let i = 0;
        for (const d of data) {
          if (!fn(d, i++)) continue;
          yield d;
        }
      },
    };
  };
}
const factors = n => filter(x => !(n % x))(range(1, n));
{
  let t = 0;
  for (let n = 300; n < 700; n++) for (const f of factors(n)) t += f;
  let want = 0;
  for (let n = 300; n < 700; n++) for (let x = 1; x < n; x++) if (n % x === 0) want += x;
  check('sum of factors', t, want);
}

// a throw from a call in the body: the catch reads what the loop changed since the region's entry
function boom(v) { if (v === 777) throw new Error('boom ' + v); return v & 1; }
function lastSeen(arr) {
  let last = -1, odd = 0;
  try {
    for (const v of arr) { last = v; odd += boom(v); }
  } catch (e) {
    return last * 10000 + odd;
  }
  return -last;
}
{
  const a = [];
  for (let i = 0; i < 1000; i++) a.push(i);
  let w = 0;
  for (let r = 0; r < 200; r++) w = lastSeen(a);
  check('catch reads the loop state', w, 777 * 10000 + 388);
  const b = a.slice(0, 500);
  check('no throw', lastSeen(b), -499);
}

// a try inside the loop's body, inside the for-of's own: the outer catch reads what the loop changed after the
// inner try ended (the outer handler still covers it)
function thrower(v) { throw new TypeError('inner ' + v); }
function nested(arr, stop) {
  let a = 0, b = 0;
  try {
    for (const v of arr) {
      try { a += v; if (v % 97 === 5) thrower(v); } catch (e) { b += 100; }
      b += 1;
      if (v === stop) boom(777);
    }
  } catch (e) {
    return a * 100000 + b;
  }
  return -b;
}
{
  const a = [];
  for (let i = 0; i < 1000; i++) a.push(i);
  let w = 0;
  for (let r = 0; r < 200; r++) w = nested(a, 777);
  check('nested try, outer catch', w, 302253 * 100000 + 778 + 800);
  check('nested try, no throw', nested(a, -1), -(1000 + 1100));
}

// the same from a generator source, the throw inside the inner generator's step
function* throwing(n) { for (let i = 0; i < n; i++) { if (i === 600) throw new RangeError('at ' + i); yield i; } }
function untilThrow(n) {
  let s = 0, last = -1;
  try {
    for (const v of throwing(n)) { s += v; last = v; }
  } catch (e) {
    return (e instanceof RangeError ? 1 : 2) * 1e9 + s * 1000 + last;
  }
  return s;
}
{
  let w = 0;
  for (let r = 0; r < 60; r++) w = untilThrow(1000);
  check('throw from the source generator', w, 1e9 + 179700 * 1000 + 599);
  check('source ends first', untilThrow(100), 4950);
}

// break: the iterator closed (its finally runs), the loop's state after it
let closed = 0;
function* counted(n) { try { for (let i = 0; i < n; i++) yield i; } finally { closed++; } }
function firstAbove(n, k) {
  let seen = 0;
  for (const v of counted(n)) { if (v > k) break; seen += v; }
  return seen;
}
{
  let w = 0;
  for (let r = 0; r < 300; r++) w = firstAbove(100, 60);
  check('break', w, 1830);
  check('closed each time', closed, 300);
}

// a for-of over an array whose element changes kind mid-loop (the region's guards on what the body computes)
function mixed(arr) { let s = 0; for (const v of arr) s += v; return s; }
{
  const nums = [];
  for (let i = 0; i < 500; i++) nums.push(i);
  let w = 0;
  for (let r = 0; r < 200; r++) w = mixed(nums);
  check('ints', w, 124750);
  nums[250] = 0.5;
  check('a double', mixed(nums), 124750 - 250 + 0.5);
  nums[251] = 'x';
  check('a string', typeof mixed(nums), 'string');
}

// a ! in an inlined method's loop (an embedded opNot: it calls nothing, so nothing is flushed for it) over values of
// every kind, its result a DataView call's littleEndian, next to a call in the same body that allocates and throws:
// the catch around the for-of reads the loop's state as the throw left it
const kinds = [0, 1, '', 'a', 2.5, NaN, 0n, 1n, null, undefined, {}, -0];
const view = new DataView(new ArrayBuffer(64));
class Rec {
  constructor(v) { this.v = v; }
  swap() {
    let h = 0;
    for (let i = 0; i < 64; i += 8) {
      const d = view.getFloat64(i, true);
      view.setFloat64(i, d + 1, !this.v);
      h += view.getUint8(i);
    }
    return h;
  }
}
function fail(r, k) { const a = [r, k, { k }]; if (k === 333) throw new Error('at ' + a[1]); return a.length; }
function swapAll(recs) {
  let s = 0, last = -1;
  try {
    for (const r of recs) {
      last = r.k;
      const t = (r.k * 3 + 1) % 7 + (r.k & 5) - (r.k >> 2) * 2;
      s += t * t - t + r.rec.swap() + fail(r.rec, r.k);
    }
  } catch (e) { return last * 1e9 + s + e.message.length; }
  return -s;
}
{
  const recs = [];
  for (let k = 0; k < 400; k++) recs.push({ k, rec: new Rec(kinds[k % kinds.length]) });
  const short = recs.slice(0, 300);
  let w = 0;
  for (let r = 0; r < 100; r++) w = swapAll(short);
  check('! of each kind', w, -2058910);
  check('! of each kind, then a throw', swapAll(recs), 333002832573);
  check('the bytes', view.getFloat64(8, true), 2);
}

// the same with a plain function inlined in the loop: the handler's exception register is the throw's to write, so
// the region does not speculate on what a temporary left in it (an entry guard that failed on every call)
function work(k) { let h = 0; for (let i = 0; i < 8; i++) h += (k + i) & 3; return h; }
function failK(k) { const a = [k, { k }]; if (k === 333) throw new Error('at ' + a[0]); return a.length; }
function sumWork(ks) {
  let s = 0, last = -1;
  try {
    for (const k of ks) {
      last = k;
      const t = (k * 3 + 1) % 7 + (k & 5) - (k >> 2) * 2;
      s += t * t - t + work(k) + failK(k);
    }
  } catch (e) { return last * 1e9 + s + e.message.length; }
  return -s;
}
{
  const ks = [];
  for (let k = 0; k < 400; k++) ks.push(k);
  const short = ks.slice(0, 300);
  let w = 0;
  for (let r = 0; r < 100; r++) w = sumWork(short);
  check('an inlined function', w, -1998410);
  check('an inlined function, then a throw', sumWork(ks), 333002765292);
}

// an inner loop in the template's own code: what only the catch reads (last, a number the region holds unboxed) is live through it (the handler's
// reads are live wherever its try covers), so the region keeps it where the throw finds it
function innerLoop(ks) {
  let s = 0, last = -1;
  try {
    for (const k of ks) {
      last = k | 0;
      let h = 0;
      for (let i = 0; i < 6; i++) h += ((k ^ i) & 7) * 3 - (i | 1) + (h >> 3);
      s += h + failK(k);
    }
  } catch (e) { return last * 1e9 + s + e.message.length; }
  return -s;
}
{
  const ks = [];
  for (let k = 0; k < 400; k++) ks.push(k);
  const short = ks.slice(0, 300);
  let w = 0;
  for (let r = 0; r < 100; r++) w = innerLoop(short);
  check('an inner loop', w, -18806);
  check('an inner loop, then a throw', innerLoop(ks), 333000020906);
}

console.log(bad === 0 ? 'ok' : 'FAILED ' + bad);
