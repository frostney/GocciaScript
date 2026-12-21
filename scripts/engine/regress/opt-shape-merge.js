// The optimizing tier skips a receiver's shape check when it knows the receiver's shape. Where paths merge it may
// know a shape only when every path into the merge knows the same one (opt-shape-merge-young.js: an object the
// region allocated)
let bad = 0;
function check(what, got, want) { if (!Object.is(got, want)) { bad++; console.log('FAIL', what, got, want); } }

// two shapes with x in different slots: each path learns its own object's shape, the merge reads x again
function mixed(a, b, n) {
  let s = 0;
  for (let i = 0; i < n; i++) {
    let o;
    if (i & 1) {
      o = a;
      s += o.y;
    } else {
      o = b;
      s += o.x;
    }
    s += 100 * o.x;
  }
  return s;
}
{
  const a = { x: 1, y: 2 };
  const b = { y: 3, x: 4 };
  for (let r = 0; r < 20; r++) {
    const n = 300 + r;
    const odd = n >> 1, even = n - odd;
    check(`mixed ${n}`, mixed(a, b, n), odd * (2 + 100) + even * (4 + 400));
  }
}

// the same, the paths the other way round
function mixed2(a, b, n) {
  let s = 0;
  for (let i = 0; i < n; i++) {
    let o;
    if (i % 3 !== 0) {
      o = b;
      s += o.x;
    } else {
      o = a;
      s += o.y;
    }
    s += 100 * o.x;
  }
  return s;
}
{
  const a = { x: 1, y: 2 };
  const b = { y: 3, x: 4 };
  for (let r = 0; r < 20; r++) {
    const n = 300 + r;
    const k = Math.floor((n + 2) / 3);
    check(`mixed2 ${n}`, mixed2(a, b, n), k * (2 + 100) + (n - k) * (4 + 400));
  }
}

// a loop's header: the shape the outer loop's body learned is not the one the inner loop's back edge brings
function turn(a, b, n) {
  let s = 0;
  for (let i = 0; i < n; i++) {
    let o = a;
    s += o.y;
    for (let j = 0; j < 3; j++) {
      s += 100 * o.x;
      o = b;
    }
  }
  return s;
}
{
  const a = { x: 1, y: 2 };
  const b = { y: 3, x: 4 };
  for (let r = 0; r < 20; r++) {
    const n = 300 + r;
    check(`turn ${n}`, turn(a, b, n), n * (2 + 100 + 400 + 400));
  }
}

// a Date and a plain object made from Date.prototype share a shape (a root shape is its prototype's): each path
// knows its own object's kind, and the merge's reads hold for both
function kinds(d, fake, n) {
  let s = 0;
  for (let i = 0; i < n; i++) {
    let o;
    if (i & 1) {
      o = d;
      s += o.k;
    } else {
      o = fake;
      s += o.k;
    }
    s += 10 * o.k + o.m;
  }
  return s;
}
{
  const d = new Date(0);
  d.k = 5;
  d.m = 1;
  const fake = Object.create(Date.prototype);
  fake.k = 6;
  fake.m = 2;
  for (let r = 0; r < 10; r++) {
    const n = 300 + r;
    const odd = n >> 1, even = n - odd;
    check(`kinds ${n}`, kinds(d, fake, n), odd * (55 + 1) + even * (66 + 2));
  }
}

console.log(bad === 0 ? 'ok' : 'FAILED ' + bad);
