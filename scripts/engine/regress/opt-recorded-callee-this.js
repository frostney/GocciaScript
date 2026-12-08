// goccia-flags: --compat-non-strict-mode
// a template's own call whose inline guard failed on its callee's template: the region's dispatch inlines the
// callees its guards recorded, each behind a test of its template. A sloppy-mode function that reads its this,
// called with none, has the global object for it: a recorded callee like that is never inlined (the inlined code
// would read an undefined this), and the baseline's call runs it
let bad = 0;
function check(what, got, want) { if (!Object.is(got, want)) { bad++; console.log('FAIL', what, got, want); } }

function* range(a, b) { for (let i = a; i < b; i++) yield i; }
function sumWith(fn) {
  return (data) => {
    let s = 0, i = 0;
    for (const d of data) s += fn(d, i++);
    return s;
  };
}
function sloppy(x) { return this === undefined ? -1000 : (this === globalThis ? x : 2000); }
const fns = [(x) => x % 7, (x) => x & 3, sloppy, (x) => x];
const want = [0, 0, 0, 0];
for (let x = 0; x < 60; x++) { want[0] += x % 7; want[1] += x & 3; want[2] += x; want[3] += x; }
{
  let total = 0, expected = 0;
  for (const [k, n] of [[0, 100], [1, 100], [2, 100], [3, 100]]) {
    for (let r = 0; r < n; r++) {
      total += sumWith(fns[k])(range(0, 60));
      expected += want[k];
    }
  }
  check('recorded callees, one a sloppy function reading this', total, expected);
}

console.log(bad === 0 ? 'ok' : 'FAILED ' + bad);
