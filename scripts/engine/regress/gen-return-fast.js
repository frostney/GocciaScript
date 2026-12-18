// A generator closed at a yield outside every try (a for-of break, return()) completes at once with nothing run;
// one inside try/finally runs its finally (which may yield again), one inside try/catch skips the catch, and one
// in yield* closes the inner iterator first. Each case runs hot and checks what ran and what the generator says.
let bad = 0;
function check(label, got, want) {
  if (got !== want) { bad++; if (bad < 10) console.log("bad " + label + " got " + got + " want " + want); }
}
let after = 0, fin = 0, caught = 0, innerClosed = 0;
function* plain(n) { for (let i = 0; i < n; i++) yield i; after++; }
function* withFinally() { try { yield 1; yield 2; } finally { fin++; } }
function* finallyYields() { try { yield 1; } finally { yield 2; } }
function* withCatch() { try { yield 1; } catch (e) { caught++; } yield 3; }
const inner = { [Symbol.iterator]() { return this; }, next() { return { value: 1, done: false }; }, return(v) { innerClosed++; return { value: v, done: true }; } };
function* delegating() { yield* inner; after++; }
function* capturing() { let x = 0; const get = () => x; x = 5; yield get; x = 6; yield get; }
function* afterTry() { try { yield 1; } finally { fin++; } yield 2; after++; }
for (let round = 0; round < 3000; round++) {
  const a0 = after, f0 = fin, c0 = caught, i0 = innerClosed;
  const p = plain(10); for (const x of p) { if (x === 3) break; }
  check("break: nothing after", after, a0); check("break: done", p.next().done, true);
  const r = plain(10); r.next(); const rr = r.return(round);
  check("return value", rr.value, round); check("return done", rr.done, true);
  const rr2 = r.return("again"); check("return again", rr2.value, "again"); check("return again done", rr2.done, true);
  check("next after return", r.next().value, undefined);
  for (const x of withFinally()) break;
  check("finally ran", fin, f0 + 1);
  const fy = finallyYields(); fy.next(); const fyr = fy.return(5);
  check("finally yields value", fyr.value, 2); check("finally yields not done", fyr.done, false);
  const fy2 = fy.next(); check("then the return value", fy2.value, 5); check("then done", fy2.done, true);
  const wc = withCatch(); wc.next(); const wcr = wc.return(7);
  check("catch skipped", caught, c0); check("catch return", wcr.value, 7); check("catch done", wcr.done, true);
  for (const x of delegating()) break;
  check("yield* closes inner", innerClosed, i0 + 1); check("yield* nothing after", after, a0);
  const cg = capturing(); const get = cg.next().value; cg.return();
  check("closure keeps value", get(), 5);
  const at = afterTry(); at.next(); at.next(); const atr = at.return(9);
  check("past the try", atr.value, 9); check("past the try finally once", fin, f0 + 2); check("past the try nothing after", after, a0);
  const fresh = plain(3); check("fresh return", fresh.return(1).value, 1); check("fresh done", fresh.next().done, true);
  const done = plain(1); done.next(); done.next(); check("finished return", done.return(4).value, 4);
}
console.log(bad === 0 ? "ok" : "bad " + bad);
