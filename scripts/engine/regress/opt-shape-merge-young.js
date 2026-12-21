// The optimizing tier stores a new object into an object it allocated since its last embedded instruction without
// the write barrier. Where paths merge it may take a receiver to be such an object only when every path into the
// merge allocated it: an old object reached on one path needs the barrier, or a collection loses the new object.
// (A minor collection between the store and the read shows it: run with a small nursery, GOCCIA_NURSERY_KB=64.)
let bad = 0;
function check(what, got, want) { if (!Object.is(got, want)) { bad++; console.log('FAIL', what, got, want); } }

// a store of a new object into either an object the loop allocated or an old one of the same shape: the old one
// needs the write barrier, or a collection loses the new object
function mk(v) { return { x: v, y: 0 }; }
function store(keep, n) {
  let o;
  for (let i = 0; i < n; i++) {
    if (i & 1) {
      o = { x: i, y: 0 };
      o.y = 1;
    } else {
      o = keep;
      o.y = o.x === null ? 0 : 2;
    }
    o.x = { v: i };
    for (let j = 0; j < 8; j++) o.y += [j, j + 1, j + 2].length;
  }
  return o;
}
function store2(keep, n) {
  let o;
  for (let i = 0; i < n; i++) {
    if (i & 1) {
      o = keep;
      o.y = o.x === null ? 0 : 2;
    } else {
      o = { x: i, y: 0 };
      o.y = 1;
    }
    o.x = { v: i };
    for (let j = 0; j < 8; j++) o.y += [j, j + 1, j + 2].length;
  }
  return o;
}
{
  const keep = mk(0);
  const churn = () => { let a = []; for (let i = 0; i < 4000; i++) { a.push([i]); if (a.length > 100) a = []; } };
  churn();
  for (let r = 0; r < 10; r++) {
    store(keep, 400 + r);
    churn();
    check(`store keep.x ${r}`, keep.x.v, 400 + r - 2 + ((400 + r) & 1));
    store2(keep, 400 + r);
    churn();
    check(`store2 keep.x ${r}`, keep.x.v, 400 + r - 1 - ((400 + r) & 1));
  }
}

console.log(bad === 0 ? 'ok' : 'FAILED ' + bad);
