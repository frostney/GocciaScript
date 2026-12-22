// Generators stepped near the frame bound: a resumed step pushes a frame in the interpreter, so a step at the bound
// throws there; compiled code's direct step copies must throw at the same depth.
function* nat(n) { let i = 0; while (i < n) { yield i; i = i + 1; } }
function stepAt(d, g) {
  if (d > 0) return stepAt(d - 1, g);
  let t = 0;
  for (const v of g) t = t + v;
  return t;
}
for (let r = 0; r < 3; r++) {
  let line = "";
  for (let d = 0; d < 60; d = d + 3) {
    const g = nat(4);
    g.next();
    try { line = line + " " + stepAt(d, g); } catch (e) { line = line + " " + e.constructor.name[0]; }
  }
  console.log(r + line);
}
console.log("done");
