// an embedded instruction's number operands are put into the frame before it, and an exit of it leaves them there: a
// register that held an object the region removed before is one of them, and the object must not be made in it (#3863)
let bad = 0;
function check(what, got, want) { if (!Object.is(got, want)) { bad++; if (bad < 20) console.log('FAIL', what, got, want); } }
class Kinds { constructor(x, y, z) { this.kind = typeof z; } }
const BoundKinds = Kinds.bind(null);
function constructs(n, C) {
  let wrong = 0;
  for (let i = 0; i < n; i++) {
    const q = 1 + (2 + ({ x: i }).x);
    const o = new C(i + 1, i + 2, i + 3);
    if (o.kind !== 'number') wrong++;
  }
  return wrong;
}
const kind = (x, y, z) => typeof z, boundKind = kind.bind(null);
function calls(n, f) {
  let wrong = 0;
  for (let i = 0; i < n; i++) {
    const q = 1 + (2 + ({ x: i }).x);
    const k = f(i + 1, i + 2, i + 3);
    if (k !== 'number') wrong++;
  }
  return wrong;
}
for (let k = 0; k < 400; k++) { constructs(40, Kinds); calls(40, kind); }
for (let k = 0; k < 4; k++) {
  check('constructs', constructs(40, BoundKinds), 0);
  check('calls', calls(40, boundKind), 0);
}
console.log(bad === 0 ? 'ok' : 'FAILED ' + bad);
