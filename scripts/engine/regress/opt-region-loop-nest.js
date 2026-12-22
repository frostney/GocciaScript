// a loop's region ends at the header of a loop outside its own nest (one before or after it) and the baseline runs
// on into that loop: a function of loops one after another, an outer loop with two inner loops (which stay in one
// region), a sum past int32 in a later loop (a deopt, the regions dropped and rebuilt with every loop warm), and a
// labelled break and continue out of an inner loop; each result checked against its closed form, call after call
let bad = 0;
function check(what, got, want) { if (!Object.is(got, want)) { bad++; console.log('FAIL', what, got, want); } }
function obj(v) { return { v: v, w: v + 1 }; }

function loops(n, m) {
  const xs = [];
  for (let i = 0; i < n; i++) xs.push(obj(i));             // loop 1
  let a = 0;
  for (let j = 0; j < m; j++) {                             // loop 2: two inner loops
    for (let i = 0; i < n; i++) a += xs[i].v;
    for (let i = n - 1; i >= 0; i--) a -= xs[i].w & 1;
  }
  let big = 0;
  for (let i = 0; i < n; i++) big += xs[i].v * 65536;       // loop 3: past int32 once n is large
  let found = -1;
  outer: for (let i = 0; i < n; i++) {                      // loop 4: labelled exits
    for (let k = 0; k < 4; k++) {
      if (k === 2) continue outer;
      if (i * 4 + k === 4 * (n - 3) + 1) { found = i; break outer; }
    }
  }
  return [a, big, found];
}
function want(n, m) {
  const sum = n * (n - 1) / 2;
  const odd = Math.floor(n / 2);                            // the i with (i + 1) & 1 = 0
  return [m * (sum - (n - odd)), sum * 65536, n - 3];
}
for (let r = 0; r < 60; r++) {
  const n = r < 30 ? 50 + r : 2000 + r;
  const got = loops(n, 3), w = want(n, 3);
  check('a ' + r, got[0], w[0]);
  check('big ' + r, got[1], w[1]);
  check('found ' + r, got[2], w[2]);
}
console.log(bad === 0 ? 'ok' : 'bad ' + bad);
