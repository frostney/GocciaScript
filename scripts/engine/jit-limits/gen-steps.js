// The branch's compiled generator and for-of paths: integer generators stepped directly, pipelines of generators,
// yields inside try blocks, yield* delegation, early closes, and a Map's entries destructured into two names.
function* nat(n) { let i = 0; while (i < n) { yield i; i = i + 1; } }
function* evens(src) { for (const x of src) { if (x % 2 === 0) yield x; } }
function* sq(src) { for (const x of src) yield x * x; }
function* guarded(n) {
  for (let i = 0; i < n; i++) {
    try { yield i; } finally { if (i === n - 1) console.log("closing " + i); }
  }
}
function* outer(n) { yield* nat(n); yield* evens(nat(n)); }
const m = new Map();
for (let i = 0; i < 12; i++) m.set("k" + i, i * 3);
let s = 0;
for (let r = 0; r < 25; r++) {
  for (const v of sq(evens(nat(30)))) s = s + v;
  for (const v of guarded(6)) { if (v === 4) break; s = s + v; }
  for (const v of outer(8)) s = s + v;
  for (const [k, v] of m) { if (v === 30) s = s + k.length; s = s + v; }
  if (r % 5 === 0) console.log(r + " " + s);
}
console.log("done " + s);
