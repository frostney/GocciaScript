// Generators whose body before the first yield is hot enough for the optimizing tier (calls with default
// parameters, a loop to the yield): every value, the defaults applied, the arguments' kinds changing mid-run
// (ints, doubles, Infinity, strings), a body that throws before its first yield, and return()/throw() at the start.
let bad = 0;
function check(label, got, want) {
  if (got !== want) { bad++; if (bad < 10) console.log("bad " + label + " got " + String(got) + " want " + String(want)); }
}
function clamp(input, min = Number.MIN_SAFE_INTEGER, max = Number.MAX_SAFE_INTEGER) { return Math.min(max, Math.max(min, input)); }
function* range(lo, hi, step = 1) {
  const s = clamp(lo < hi ? (step > 0 ? step : -step) : step > 0 ? -step : step);
  const a = clamp(lo), b = clamp(hi);
  for (let i = a; a < b ? i <= b : i >= b; i += s) yield i;
}
function* thrower(n) { if (n % 3 === 0) throw new Error("t" + n); const k = clamp(n); yield k; }
function sum(it, limit) { let t = 0, c = 0; for (const v of it) { t += v; if (++c >= limit) break; } return t + ":" + c; }
for (let round = 0; round < 6000; round++) {
  const n = round % 50;
  check("ints", sum(range(1, n), 1000), n === 0 ? "1:2" : n * (n + 1) / 2 + ":" + n);
  const r = [...range(1, 5)]; check("spread", r.join(","), "1,2,3,4,5");
  check("down", [...range(5, 1)].join(","), "5,4,3,2,1");
  check("step", [...range(0, 10, 3)].join(","), "0,3,6,9");
  if (round > 3000) {
    check("double", [...range(0.5, 2.5)].join(","), "0.5,1.5,2.5");
    check("infinite", sum(range(1, Infinity), 4), "10:4");
    check("string step", [...range(0, 4, "2")].join(","), "0,2,4");
  }
  let msg = "";
  try { for (const v of thrower(round)) msg = "v" + v; } catch (e) { msg = e.message; }
  check("thrower", msg, round % 3 === 0 ? "t" + round : "v" + round);
  const g = range(1, 3); check("return at start", g.return(7).value, 7); check("then done", g.next().done, true);
  const h = range(1, 3); let caught = ""; try { h.throw(new Error("x")); } catch (e) { caught = e.message; } check("throw at start", caught, "x");
  const m = range(1, 3); check("manual 1", m.next().value, 1); check("manual 2", m.next().value, 2);
}
console.log(bad === 0 ? "ok" : "bad " + bad);
