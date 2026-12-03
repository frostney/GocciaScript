// A loop join whose register one predecessor kept tagged (a number only stored, never read as one, on that path):
// the optimizing tier unboxes it at the end of that predecessor, checked, and a failed check resumes at the join.
// After warm-up with ints, the same paths get doubles and strings.
let bad = 0;
function check(what, got, want) { if (!Object.is(got, want)) { bad++; console.log('FAIL', what, got, want); } }

class Towers {
  constructor() { this.count = 0; }
  leaf(a) { this.count += 1; if (a === -999) { throw new Error('x'); } }
  rec(n, a, b) {
    if (n <= 1) {
      this.leaf(a);
    } else {
      const other = (3 - a) - b;
      this.rec(n - 1, a, other);
      this.leaf(a);
      this.rec(n - 1, other, b);
    }
    return n;
  }
}
const t = new Towers();
let s = 0;
for (let i = 0; i < 3000; i++) s += t.rec(6, 0, 1);
check('warm sum', s, 18000);
check('warm count', t.count, 3000 * 63);
check('double n', t.rec(1.5, 0, 1), 1.5);
check('string n', t.rec('2', 0, 1), '2');
check('double peg', t.rec(1, 0.5, 1), 1);
check('int again', t.rec(2, 0, 1), 2);
check('count after', t.count, 3000 * 63 + 3 + 3 + 1 + 3);

function mix(xs) {
  let acc = 0;
  for (let i = 0; i < xs.length; i++) {
    let v = acc;
    if (xs[i] > 0) v = xs[i];
    acc = v + 1;
  }
  return acc;
}
const ints = Array.from({ length: 200 }, (_, i) => (i % 3) - 1);
let m = 0;
for (let k = 0; k < 300; k++) m += mix(ints);
// the last three elements -1, 0 and 1 leave 4: a 1 sets it, each step adds one
check('mix ints', m, 300 * 4);
check('mix doubles', mix([0.5, -1, 2.25, -1]), 4.25);
check('mix string', mix([-1, '7', -1]), '711');

console.log(bad === 0 ? 'ok' : 'FAILED ' + bad);
