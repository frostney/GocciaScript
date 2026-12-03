// compiled code closing an iterator record (opIterClose: a destructuring left unfinished, a for-of break or
// return), its return method's errors and non-object results, a generator closed by a break; and generators
// suspended and resumed by a compiled for-of at a yield inside a try (a for-of's own record, try/catch/finally),
// with a throw caught inside, an early break that runs the finally blocks, and throw() from outside. Each case
// runs cold and then hot (compiled), and must give the same results as the first time (expected values: Node).
let bad = 0;
function check(what, got, want) { if (!Object.is(got, want)) { bad++; console.log('FAIL', what, got, want); } }

let closes = 0;
class It {
  constructor(n, kind) { this.i = 0; this.n = n; this.kind = kind; }
  [Symbol.iterator]() { return this; }
  next() { return this.i < this.n ? { value: this.i++, done: false } : { value: undefined, done: true }; }
  return() {
    closes++;
    if (this.kind === 1) throw new Error('ret-throw');
    if (this.kind === 2) return 5;
    return { done: true };
  }
}
function destr(n) { const [a, b] = new It(n); return (a ?? -1) + (b ?? -1); }
function brk() { let s = 0; for (const x of new It(10)) { s += x; if (x === 3) break; } return s; }
function ret() { for (const x of new It(10)) { if (x === 2) return x * 10; } return -1; }
function retThrow() { try { const [a] = new It(5, 1); return a; } catch (e) { return e.message; } }
function retNotObj() { try { const [a] = new It(5, 2); return a; } catch (e) { return e.constructor.name; } }
let fins = 0;
function* three() { try { yield 1; yield 2; yield 3; } finally { fins++; } }
function genBrk() { let s = 0; for (const x of three()) { s += x; if (x === 2) break; } return s; }
const map = new Map([['a', 1], ['b', 2], ['c', 3]]);
function mapDestr() { let s = ''; for (const [k, v] of map) s += k + v; return s; }
function* entries() { for (let [name, entry] of map) yield name + ':' + entry; }
function genDestr() { const out = []; for (const x of entries()) out.push(x); return out.join(','); }
function holes() { const [a, , c] = [1, 2, 3, 4]; return a + c; }
function closeRound() {
  return JSON.stringify([destr(0), destr(1), destr(5), brk(), ret(), retThrow(), retNotObj(), genBrk(), mapDestr(),
    genDestr(), holes()]);
}

const log = [];
function* inner(n, tag) { try { for (let i = 0; i < n; i++) yield i; } finally { log.push('close ' + tag); } }
function* outer(n) {
  let k = 0;
  for (const v of inner(n, 'o' + n)) {
    try { if (v === 3 && n === 7) throw new Error('boom'); yield v * 2; }
    catch (e) { yield 'caught ' + e.message; }
    finally { k++; }
  }
  yield 'k=' + k;
}
function collect(n) { const r = []; for (const x of outer(n)) r.push(x); return r.join(','); }
function early(n) { const r = []; for (const x of outer(n)) { r.push(x); if (r.length === 3) break; } return r.join(','); }
function thrower(n) {
  const g = outer(n); const r = [];
  r.push(g.next().value); r.push(g.next().value);
  try { g.throw(new Error('in')); } catch (e) { r.push('out:' + e.message); }
  r.push(String(g.next().done));
  return r.join(',');
}

const want = '[-2,-1,1,6,20,"ret-throw","TypeError",3,"a1b2c3","a:1,b:2,c:3",4]';
for (let i = 0; i < 3000; i++) {
  const got = closeRound();
  if (got !== want) { check('close round ' + i, got, want); break; }
  const n = i % 2 ? 7 : 5;
  const c = collect(n), cw = n === 7 ? '0,2,4,caught boom,8,10,12,k=7' : '0,2,4,6,8,k=5';
  if (c !== cw) { check('collect ' + n + ' round ' + i, c, cw); break; }
  if (early(5) !== '0,2,4') { check('early round ' + i, early(5), '0,2,4'); break; }
  if (i % 100 === 0 && thrower(5) !== '0,2,false') { check('thrower round ' + i, thrower(5), '0,2,false'); break; }
}
check('return calls', closes, 15000);
check('finally on break', fins, 3000);
check('inner closes', log.length, 6000);   // (thrower's generators stay suspended: their inner ones stay open)

console.log(bad === 0 ? 'ok' : 'FAILED ' + bad);
