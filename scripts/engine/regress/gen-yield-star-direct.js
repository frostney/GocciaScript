// yield* over a generator whose next is the intrinsic one, resumed directly by the delegating generator (no
// iterator result object between them): recursive delegation as a tree walk does it, the inner generator's return
// value as yield*'s value, a delegate that is not a generator (its results as they are), a throw from the inner
// generator caught around the yield*, an early break that runs the inner finally, next(value) received through
// the delegation, and throw() and return() forwarded through it; cold and then hot (expected values: Node)
let bad = 0;
function check(what, got, want) { if (!Object.is(got, want)) { bad++; console.log('FAIL', what, got, want); } }

class Dir {
  constructor(name, kids) { this.name = name; this.kids = kids; }
  *walk() { for (const k of this.kids) { if (k instanceof Dir) yield* k.walk(); else yield this.name + "/" + k; } }
  *dirs() { for (const k of this.kids) { if (!(k instanceof Dir)) continue; yield* k.dirs(); yield k.name; } }
}
const tree = new Dir("r", ["a", new Dir("x", ["b", new Dir("y", ["c", "d"]), "e"]), "f", new Dir("z", [])]);
function* inner(n) { for (let i = 0; i < n; i++) yield i; return "ret" + n; }
function* outerRet(n) { const r = yield* inner(n); yield r; }
const userIt = { i: 0, [Symbol.iterator]() { return this; }, next() { return this.i < 3 ? { value: "u" + this.i++, done: false } : { value: "uend", done: true }; } };
function* viaUser() { userIt.i = 0; const r = yield* userIt; yield r; }
function* thrower() { yield 1; throw new Error("inner boom"); }
function* catchOuter() { try { yield* thrower(); } catch (e) { yield "caught " + e.message; } }
let fin = 0;
function* finInner() { try { yield 1; yield 2; } finally { fin++; } }
function* delegFin() { yield* finInner(); }
function earlyBreak() { const r = []; for (const x of delegFin()) { r.push(x); break; } return r.join(","); }
function* recv() { const a = yield "first"; yield "got " + a; }
function* delegRecv() { return yield* recv(); }
function nextCalls() {
  const g = delegRecv(); const a = g.next(), b = g.next("X"), c = g.next();
  return [a.value, a.done, b.value, b.done, c.value, c.done, a !== b].join(",");
}
function throwThrough() {
  const g = delegFin(); g.next();
  let m; try { g.throw(new Error("ext")); } catch (e) { m = e.message; }
  return m + "," + g.next().done;
}
function returnThrough() { const g = delegFin(); g.next(); const r = g.return(7); return r.value + "," + r.done + "," + g.next().done; }
function round() {
  return JSON.stringify([[...tree.walk()].join(","), [...tree.dirs()].join(","), [...outerRet(3)].join(","),
    [...viaUser()].join(","), [...catchOuter()].join(","), earlyBreak(), nextCalls(), throwThrough(), returnThrough()]);
}
const want = '["r/a,x/b,y/c,y/d,x/e,r/f","y,x,z","0,1,2,ret3","u0,u1,u2,uend","1,caught inner boom","1","first,false,got X,false,,true,true","ext,true","7,true,true"]';
for (let i = 0; i < 3000; i++) {
  const got = round();
  if (got !== want) { check('round ' + i, got, want); break; }
}
check('inner finally runs', fin, 9000);

console.log(bad === 0 ? 'ok' : 'FAILED ' + bad);
