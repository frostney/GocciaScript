// The optimizing tier remembers which register's value rax still holds, to skip reloading it. That memory may
// carry into a block only when the block's one way in is falling through from the block before it: a merge
// reached by a jump from a path that left another value in rax reloads it. Each branch of an if/else leaves a
// different object in rax, so a stale rax reads the wrong object's field.
let bad = 0;
function check(what, got, want) { if (!Object.is(got, want)) { bad++; console.log('FAIL', what, got, want); } }

// the then-branch ends with another field in rax and jumps to the merge; the else-branch falls through with o
function pick(a, b, n) {
  let sum = 0;
  for (let i = 0; i < n; i++) {
    let o, other;
    if (i & 1) {
      o = a.left;
      other = a.right;
    } else {
      o = b.left;
    }
    sum += o.v;
    if (other !== undefined) sum += 1000 * other.v;
  }
  return sum;
}
{
  const a = { left: { v: 1 }, right: { v: 7 } };
  const b = { left: { v: 2 }, right: { v: 9 } };
  for (let r = 0; r < 20; r++) {
    const n = 300 + r;
    const odd = n >> 1, even = n - odd;
    check(`pick ${n}`, pick(a, b, n), odd * 1 + even * 2 + 1000 * 7 * odd);
  }
}

// the same with the branches the other way round: the else-branch leaves the other object
function pick2(a, b, n) {
  let sum = 0;
  for (let i = 0; i < n; i++) {
    let o, other;
    if (i % 3 === 0) {
      o = a.left;
    } else {
      o = b.left;
      other = b.right;
    }
    sum += o.v;
    if (other !== undefined) sum += 1000 * other.v;
  }
  return sum;
}
{
  const a = { left: { v: 1 }, right: { v: 7 } };
  const b = { left: { v: 2 }, right: { v: 9 } };
  for (let r = 0; r < 20; r++) {
    const n = 300 + r;
    const k = Math.floor((n + 2) / 3);
    check(`pick2 ${n}`, pick2(a, b, n), k * 1 + (n - k) * 2 + 1000 * 9 * (n - k));
  }
}

// a chain of straight-line blocks: the field read on the far side of each fallthrough is the one stored before it
function chain(o, n) {
  let s = 0;
  for (let i = 0; i < n; i++) {
    const p = o.next;
    if (p === null) break;
    const q = p.next;
    s += p.v + 10 * q.v;
  }
  return s;
}
{
  const o = { v: 1, next: { v: 2, next: { v: 3, next: null } } };
  for (let r = 0; r < 10; r++) check(`chain ${r}`, chain(o, 400), 400 * (2 + 30));
}

console.log(bad === 0 ? 'ok' : 'FAILED ' + bad);
