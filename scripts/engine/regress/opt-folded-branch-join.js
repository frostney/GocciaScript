// joins one of whose predecessors is a branch the optimizing tier folded to its other way (while (true)): the
// edge is never taken, so nothing the join needs (a shape check, a number unboxed for a phi) may be placed at that
// predecessor's end, where it would run on the way the branch does take
let bad = 0;
function check(what, got, want) { if (got !== want) { bad++; console.log("FAIL " + what + " " + got + " " + want); } }

function mk(a, b) { return { a: a, b: b }; }
function run(n, objs) {
  let s = 0;
  for (let k = 0; k < n; k++) {
    let i = 0;
    let o = objs[0];
    while (true) {
      o = objs[i % objs.length];
      i++;
      if (o.a > 3) break;
      s += o.a;
    }
    s += o.b;
  }
  return s;
}
const objs = [mk(1, 10), mk(2, 20), mk(3, 30), mk(4, 40)];
let r = 0;
for (let k = 0; k < 300; k++) r = run(200, objs);
// a double phi at the exit
function dbl(n) {
  let x = 0.5;
  let s = 0;
  for (let k = 0; k < n; k++) {
    let i = 0;
    while (true) { i++; x = x + 0.25; if (i > 3) break; }
    s += x;
  }
  return s;
}
let d = 0;
for (let k = 0; k < 300; k++) d = dbl(100);
let want = 0, x = 0.5; for (let k = 0; k < 100; k++) { x += 1; want += x; }
check("break shape", r, 200 * (6 + 40));
check("double phi", d, want);

let ctr = 0;
function next() { ctr++; return { a: ctr % 7, b: ctr }; }
function f(n) {
  let o = next();
  while (true) {
    o = next();
    if (o.a > n) break;
    o.seen = 1;
  }
  return o.b;
}
let s = 0;
for (let k = 0; k < 20000; k++) s += f(5) % 7;
// every f returns when a = 6: b % 7 is 6
check("added property", s, 20000 * 6);
console.log(bad === 0 ? "ok" : "FAILED " + bad);
