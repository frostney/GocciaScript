// compiled code's new of a class whose field initializer it runs inline (XJitFieldInit) places the initializer's
// frame past the constructor's registers, above StackTop, and raised StackTop over the slots below it that nothing
// wrote. deep()'s young objects were left there past every frame's registers (so no collection cleared them, and
// caller's loop collects without scanning them); the initializer's allocations then collected stale pointers. Prints
// ok.
function deep(a) {
  const o1 = { a }, o2 = { o1 }, o3 = { o2 }, o4 = { o3 }, o5 = { o4 }, o6 = { o5 }, o7 = { o6 }, o8 = { o7 };
  const o9 = { o8 }, o10 = { o9 }, o11 = { o10 }, o12 = { o11 }, o13 = { o12 }, o14 = { o13 }, o15 = { o14 };
  const o16 = { o15 }, o17 = { o16 }, o18 = { o17 }, o19 = { o18 }, o20 = { o19 }, o21 = { o20 }, o22 = { o21 };
  return o22.o21 !== undefined;
}
class C {
  f1 = [1]; f2 = { a: [2] }; f3 = [3, [3]]; f4 = { a: [4] };
  constructor(i) { this.i = i; }
}
function caller(i) {
  deep(i);
  let k = 0;
  while (k < 400) k = [k + 1][0];
  const c = new C(i);
  return c.i + c.f4.a[0];
}
let n = 0;
for (let i = 0; i < 300; i++) n += caller(i);
if (n !== (300 * 299) / 2 + 300 * 4) throw new Error("bad " + n);
console.log("ok");
