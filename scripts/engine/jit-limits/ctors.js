// constructions and tail calls where compiled code once skipped the interpreter's charges or frames: a derived
// class's implicit constructor, a class whose fields run before its constructor's frame, and tail recursion under a
// frame bound smaller than the tail-call floor's default, a super call whose parent has fields, and fields that call
function g(k) { return k; }
class A { x = g(1); }
class B extends A {}
class C { y = 2; constructor(v) { this.v = v; } }
let n = 0;
for (let i = 0; i < 50; i++) {
  const b = new B();
  const c = new C(i);
  n = (n + b.x + c.y + c.v) | 0;
}
console.log(n);
const down = (k) => k === 0 ? 7 : down(k - 1);
try { console.log(down(60)); } catch (e) { console.log(e.name); }
try { console.log(down(25)); } catch (e) { console.log(e.name); }
function deepB(d) { return d === 0 ? new B().x : deepB(d - 1) + 0; }
function deepC(d) { return d === 0 ? new C(d).y : deepC(d - 1) + 0; }
let ok = "";
for (let d = 20; d < 50; d++) {
  try { deepB(d); ok += "b"; } catch (e) { ok += "-"; }
  try { deepC(d); ok += "c"; } catch (e) { ok += "-"; }
}
console.log(ok);
