// a region compiled at an inner loop's header also covers the outer loop's body around it; a guard there that fails
// (a callee's closure made anew on every call, before the loops) condemns the region, and the baseline then reaches the
// inner loop's header from before that loop, not through a back edge: the region must not be entered there again,
// or it fails the same guard on every outer iteration and is never dropped (a count-down only runs on back edges).
// GOCCIA_OPTLOG=1 shows the deopts: a few, not one per outer iteration
let bad = 0;
function check(what, got, want) { if (!Object.is(got, want)) { bad++; console.log('FAIL', what, got, want); } }

function Box(f) { this.f = f; }
function run(k, m, n) {
  const b = new Box(function (x) { return x + k; });
  let t = 0;
  for (let j = 0; j < m; j++) {
    t += b.f(j);
    for (let i = 0; i < n; i++) t += i;
  }
  return t;
}
{
  let got = 0, want = 0;
  for (let r = 0; r < 20; r++) {
    got += run(r, 500, 60);
    want += 500 * (60 * 59 / 2) + 500 * 499 / 2 + 500 * r;
  }
  check('outer loop around a compiled inner loop', got, want);
}

console.log(bad === 0 ? 'ok' : 'FAILED ' + bad);
if (bad) throw new Error('opt-loop-entry-deopt: ' + bad + ' failures');
