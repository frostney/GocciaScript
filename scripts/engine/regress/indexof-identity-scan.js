// Array.prototype.indexOf of an object, a symbol, a boolean, null or undefined compares bits, sixteen elements a
// step on a CPU with AVX2 once sixteen or more remain from the start index. Each case is checked against a plain
// loop: every length up to 70, the value at every position (and at two), absent, every start index (negative
// too), holes (which never match undefined), and the values that are not compared by bits.
let bad = 0;
function expected(a, x, from) {
  let n = a.length, k = from === undefined ? 0 : Math.trunc(from);
  if (k < 0) k = Math.max(n + k, 0);
  for (; k < n; k++) if (k in a && a[k] === x) return k;
  return -1;
}
function check(label, a, x, from) {
  const got = from === undefined ? a.indexOf(x) : a.indexOf(x, from);
  const want = expected(a, x, from);
  if (got !== want) { bad++; if (bad < 10) console.log("bad " + label + " len " + a.length + " from " + from + " got " + got + " want " + want); }
}
const objs = [];
for (let i = 0; i < 80; i++) objs.push({ i });
const target = { t: 1 }, sym = Symbol("s");
for (let round = 0; round < 3; round++) {
  for (let len = 0; len <= 70; len++) {
    const base = objs.slice(0, len);
    check("absent", base, target);
    for (let p = 0; p < len; p++) {
      const a = base.slice(); a[p] = target;
      check("at " + p, a, target);
      if (p + 7 < len) { a[p + 7] = target; check("twice " + p, a, target); }
      check("from " + p, a, target, p);
      check("from past " + p, a, target, p + 1);
      check("from neg " + p, a, target, p - len);
    }
  }
  for (const x of [sym, true, false, null, undefined]) {
    for (const len of [15, 16, 17, 31, 32, 33, 48, 64, 65]) {
      for (const p of [0, 1, 15, 16, len - 1]) {
        if (p >= len) continue;
        const a = objs.slice(0, len); a[p] = x;
        check(String(x) + " at " + p, a, x);
      }
    }
  }
  // holes: undefined never matches one; a hole past the match does not matter
  const h = objs.slice(0, 40); delete h[20]; check("hole undefined", h, undefined); h[33] = undefined; check("hole then undefined", h, undefined);
  const h2 = new Array(50); h2[45] = target; check("sparse", h2, target);
  // numbers, strings and bigints compare by value, not bits
  const nums = []; for (let i = 0; i < 40; i++) nums.push(i + 0.5); nums.push(-0);
  check("zero", nums, 0); check("nan", [...nums, NaN], NaN); check("num", nums, 30.5);
  const strs = []; for (let i = 0; i < 40; i++) strs.push("s" + i);
  check("str", strs, "s" + 37);
  // a length shorter than the elements (array-like through call) and a fromIndex at or past the length
  check("from len", objs, objs[5], 80); check("from big", objs, objs[5], 1e9);
  const like = { length: 20 }; for (let i = 0; i < 30; i++) like[i] = objs[i];
  const got = Array.prototype.indexOf.call(like, objs[25]); if (got !== -1) { bad++; console.log("bad array-like " + got); }
}
console.log(bad === 0 ? "ok" : "bad " + bad);
