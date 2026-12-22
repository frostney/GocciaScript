// next() at a generator's last yield, where the next instruction returns: the completion's value (undefined, a
// local set before the yield, the value sent in by `return yield`), a captured variable the sent value or a closure
// changes, try/finally and yield* around the last yield, an empty body, and the generator's state afterwards.
let bad = 0;
function check(label, got, want) {
  if (got !== want) { bad++; if (bad < 10) console.log("bad " + label + " got " + String(got) + " want " + String(want)); }
}
function* bare() { yield 1; }
function* local(n) { const x = n * 2; yield n; return x; }
function* sent() { return yield 1; }
let peek;
function* capturedSent() { let y = 0; peek = () => y; y = yield 1; }
function* capturedReturn() { let z = 1; const bump = () => { z += 10; }; yield bump; return z; }
let fin = 0;
function* withFinally() { try { yield 1; } finally { fin++; } }
function* inner() { yield 1; return "inner"; }
function* delegating() { return yield* inner(); }
function* empty() {}
for (let round = 0; round < 4000; round++) {
  const b = bare(); b.next(); const br = b.next();
  check("bare value", br.value, undefined); check("bare done", br.done, true);
  check("bare after", b.next().done, true);
  const l = local(round); check("local first", l.next().value, round);
  const lr = l.next(); check("local value", lr.value, round * 2); check("local done", lr.done, true);
  check("local after", l.next().value, undefined);
  const s = sent(); s.next(); const sr = s.next(round); check("sent value", sr.value, round); check("sent done", sr.done, true);
  const s2 = sent(); s2.next(); check("sent nothing", s2.next().value, undefined);
  const c = capturedSent(); c.next(); c.next("got" + round); check("captured sent", peek(), "got" + round);
  const cr = capturedReturn(); const bump = cr.next().value; bump(); check("captured return", cr.next().value, 11);
  const f0 = fin; const w = withFinally(); w.next(); const wr = w.next(); check("finally ran", fin, f0 + 1); check("finally done", wr.done, true);
  const d = delegating(); d.next(); const dr = d.next(); check("yield* value", dr.value, "inner"); check("yield* done", dr.done, true);
  const e = empty(); const er = e.next(); check("empty done", er.done, true); check("empty value", er.value, undefined);
  const t = local(1); t.next(); t.next(); let threw = false; try { t.throw(new Error("x")); } catch (err) { threw = true; } check("throw after done", threw, true);
  const a = [...local(3)]; check("spread", a.length + ":" + a[0], "1:3");
}
console.log(bad === 0 ? "ok" : "bad " + bad);
