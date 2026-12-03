// generators stepped by compiled for-of loops, the step made from the loop's code and the yield suspending in the
// generator's code: values and done; yields inside try, whose handlers must go with the suspension (a throw out of
// the consumer's loop must not land in the generator's catch); closures over the generator's variables (open
// upvalues, which stay with the frame); many live registers, the highest of them live; a generator whose state
// array outlives collections while each step leaves a fresh object live across the yield (an old state array is
// remembered: --gc-verify checks it); and generators also resumed by next() calls, spread and break
let bad = 0;
function check(what, got, want) { if (!Object.is(got, want)) { bad++; console.log('FAIL', what, got, want); } }

function* count(n) { for (let i = 0; i < n; i++) yield i; }
function sumCount(n) { let s = 0, k = 0; for (const v of count(n)) { s += v; k++; } return s * 1000 + k; }

function* tries(n) {
  let c = 0;
  for (let i = 0; i < n; i++) {
    try { yield i; if (i % 3 === 2) throw i; } catch (e) { c += e; } finally { c++; }
  }
  yield -c;
}
function sumTries(n) { let s = 0; try { for (const v of tries(n)) s += v; } catch (e) { s = -1e9 - e; } return s; }

function* closures(n) { for (let i = 0; i < n; i++) { const f = () => i * 7; yield f; } }
function pad(a, b, c, d) { const x = [a, b, c, d, a + b, c + d]; return x.length; }
function sumClosures(n) { let s = 0; for (const f of closures(n)) { s += pad(1, 2, 3, 4); s += f(); } return s; }
function* accum(n) { let acc = 0; const add = (v) => { acc += v; }; for (let i = 0; i < n; i++) { add(i); yield acc; } }
function sumAccum(n) { let s = 0; for (const v of accum(n)) s += v + pad(5, 6, 7, 8); return s; }

function* many(n) {
  let a = 1, b = 2, c = 3, d = 4, e = 5, f = 6, g = 7, h = 8;
  for (let i = 0; i < n; i++) { a += i; h += a; yield a + b + c + d + e + f + g; g += h % 5; }
  yield h;
}
function sumMany(n) { let s = 0; for (const v of many(n)) s = (s * 31 + v) % 1000003; return s; }

let total = 0;
function* fresh(n) {
  for (let i = 0; i < n; i++) { const o = { v: i, s: 'k' + i, a: [i, i + 1] }; yield i; total += o.v + o.s.length + o.a[1]; }
}
function sumFresh(n) {
  total = 0;
  let junk = 0;
  for (const x of fresh(n)) { const t = [x, { x }, 'j' + x]; junk += t.length; }
  return total + junk;
}

function* inner(n) { for (let i = 0; i < n; i++) yield i; return n; }
function* outer(n) { let r = 0; for (let i = 0; i < n; i++) r += yield* inner(i % 5); yield r; }
function sumOuter(n) { let s = 0; for (const v of outer(n)) s += v; return s; }

function nexts(n) { const g = count(n); let s = 0, r; while (!(r = g.next()).done) s += r.value; return s; }
function spreads(n) { return [...count(n)].length + [...tries(4)].length; }
function early(n) { let s = 0; for (const v of tries(n)) { if (v > 10) break; s += v; } return s; }

function* tryLoop(n) {
  let s = 0;
  for (let k = 0; k < 3; k++) {
    try { for (let i = 0; i < n; i++) { yield i; if (i === n - 1) throw k; } } catch (e) { s += e + 1; }
  }
  yield -s;
}
function sumTryLoop(n) { let s = 0; try { for (const v of tryLoop(n)) s += v; } catch (e) { s = -1e9 - e; } return s; }

function* young(n) { let s = 0; for (let i = 0; i < n; i++) { const o = [i, i + 1, i + 2]; yield i; s += o[0] + o[2]; } yield s; }
function sumYoung(n) { let s = 0; for (const x of young(n)) { const t = [x, x, x, x]; s += t.length + x; } return s; }

function* lastLive(n) { let s = 0; for (let i = 0; i < n; i++) { const t = i * 3 + 1; yield; s += t; } yield s; }
function sumLastLive(n) { let s = 0; for (const v of lastLive(n)) if (v !== undefined) s += v; return s; }
function* guarded(n) { for (let i = 0; i < n; i++) { try { yield i; } catch (e) { yield -1; } } }
function throwInLoop(n) { let s = 0; for (const v of guarded(n)) { s += v; if (v === n - 5) throw new RangeError('x' + s); } return s; }
function sumThrowInLoop(n) { try { return throwInLoop(n); } catch (e) { return e.message; } }
const cases = [
  ['count', () => sumCount(300)],
  ['tries', () => sumTries(300)],
  ['closures', () => sumClosures(300)],
  ['accum', () => sumAccum(300)],
  ['many', () => sumMany(300)],
  ['fresh', () => sumFresh(3000)],
  ['outer', () => sumOuter(300)],
  ['nexts', () => nexts(300)],
  ['spreads', () => spreads(300)],
  ['early', () => early(300)],
  ['tryLoop', () => sumTryLoop(100)],
  ['young', () => sumYoung(3000)],
  ['lastLive', () => sumLastLive(300)],
  ['throwInLoop', () => sumThrowInLoop(200)],
];
const want = { count: 44850300, tries: 29500, closures: 315750, accum: 4501750, many: 749143, fresh: 9022890, outer: 1200,
  nexts: 44850, spreads: 305, early: 55, tryLoop: 14844, young: 13513504, lastLive: 134850, throwInLoop: 'x19110' };
for (let r = 0; r < 20; r++) for (const [name, f] of cases) check(name + ' ' + r, f(), want[name]);
console.log(bad === 0 ? 'ok' : 'FAILED ' + bad);
