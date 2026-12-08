// The optimizing tier, two paths:
// - a method call whose receiver it cannot see (an array's element) takes the method every receiver's prototype
//   holds as the callee to inline when it is a short function, and its guard compares the closure: a method
//   replaced on the prototype, by another function or another closure of the same one, runs the new one
// - kind inference goes on after it gives an instruction to the baseline's code (embedded): that instruction's
//   writes are tagged, and an index it would have unboxed stays tagged
let bad = 0;
function check(what, got, want) { if (!Object.is(got, want)) { bad++; console.log('FAIL', what, got, want); } }

class P {
  constructor(v) { this.v = v; }
  twice() { return this.v * 2; }
  long() {
    let r = this.v;
    r = r + 1; r = r * 3; r = r - 2; r = r % 1000; r = r + this.v; r = r * 2; r = r - 7; r = r + 11;
    r = r * 5; r = r % 977; r = r + 3; r = r - this.v; r = r * 7; r = r % 991; r = r + 1;
    return r;
  }
}
function longOf(v) {
  let r = v;
  r = r + 1; r = r * 3; r = r - 2; r = r % 1000; r = r + v; r = r * 2; r = r - 7; r = r + 11;
  r = r * 5; r = r % 977; r = r + 3; r = r - v; r = r * 7; r = r % 991; r = r + 1;
  return r;
}
const items = [];
for (let i = 0; i < 50; i++) items.push(new P(i));
function sumTwice(arr) { let s = 0; for (let i = 0; i < arr.length; i++) s += arr[i].twice(); return s; }
function sumLong(arr) { let s = 0; for (let i = 0; i < arr.length; i++) s += arr[i].long(); return s; }
function times(k) { return function () { return this.v * k; }; }
{
  let sv = 0, sl = 0;
  for (let i = 0; i < 50; i++) { sv += i; sl += longOf(i); }
  let got = 0, want = 0;
  for (let r = 0; r < 300; r++) { got += sumTwice(items); want += 2 * sv; }
  check('a prototype method, receivers unknown', got, want);
  P.prototype.twice = function () { return this.v * 3 + 1; };
  got = 0; want = 0;
  for (let r = 0; r < 300; r++) { got += sumTwice(items); want += 3 * sv + 50; }
  check('the method replaced by another function', got, want);
  P.prototype.twice = times(5);
  got = 0; want = 0;
  for (let r = 0; r < 300; r++) { got += sumTwice(items); want += 5 * sv; }
  check('replaced by a closure', got, want);
  P.prototype.twice = times(7);
  got = 0; want = 0;
  for (let r = 0; r < 300; r++) { got += sumTwice(items); want += 7 * sv; }
  check('replaced by another closure of the same function', got, want);
  class Q extends P { twice() { return -this.v; } }
  const mixed = items.map((p, i) => (i % 3 === 0 ? new Q(p.v) : p));
  let wm = 0;
  for (let i = 0; i < 50; i++) wm += i % 3 === 0 ? -i : 7 * i;
  got = 0; want = 0;
  for (let r = 0; r < 300; r++) { got += sumTwice(mixed); want += wm; }
  check('a subclass overriding it among the receivers', got, want);
  got = 0; want = 0;
  for (let r = 0; r < 300; r++) { got += sumLong(items); want += sl; }
  check('a long method', got, want);
}

// an element read into a captured variable (the baseline's code: the tier does not write a captured register),
// its index a tagged value the tier would unbox; the index read again after it
function intoCaptured(arr, idx, n) {
  let v = 0;
  const peek = () => v;
  let s = 0;
  for (let i = 0; i < n; i++) {
    const j = idx[i % idx.length];
    v = arr[j];
    s += peek() + j * 3 + (j > 2 ? 1 : 0);
  }
  return s;
}
{
  const arr = [10, 20, 30, 40, 50], idx = [4, 0, 3, 1, 2];
  let want1 = 0;
  for (let i = 0; i < 400; i++) { const j = idx[i % 5]; want1 += arr[j] + j * 3 + (j > 2 ? 1 : 0); }
  let got = 0, want = 0;
  for (let r = 0; r < 200; r++) { got += intoCaptured(arr, idx, 400); want += want1; }
  check('an element read into a captured variable', got, want);
}

// an add that becomes a string concatenation (embedded) into a register that held a number
function concatLen(n, suffix) {
  let out = 0;
  for (let i = 0; i < n; i++) {
    let t = i * 2;
    t = t + suffix;
    out += t.length;
    t = i;
    out += t;
  }
  return out;
}
function concatWant(n, suffix) {
  let out = 0;
  for (let i = 0; i < n; i++) out += String(i * 2).length + suffix.length + i;
  return out;
}
{
  let got = 0, want = 0;
  for (let r = 0; r < 200; r++) { got += concatLen(300, 'ab'); want += concatWant(300, 'ab'); }
  check('a number register written by a string concatenation', got, want);
}
// the same register read as a number after it ('' + a digit string)
function concatNum(n, suffix) {
  let out = 0;
  for (let i = 0; i < n; i++) {
    let t = i * 2;
    t = t + suffix;
    out += t * 3 - i;
  }
  return out;
}
{
  let got = 0, want = 0;
  for (let r = 0; r < 200; r++) { got += concatNum(300, ''); want += 5 * (299 * 300 / 2); }
  check('a concatenation read as a number', got, want);
  got = 0; want = 0;
  for (let r = 0; r < 200; r++) { got += concatNum(30, '1'); for (let i = 0; i < 30; i++) want += Number(String(i * 2) + '1') * 3 - i; }
  check('a concatenation of digits read as a number', got, want);
}

// a loop variable that becomes a string on a later trip round (the kinds rise along the back edge)
function late(n) {
  let x = 1, s = 0;
  for (let i = 0; i < n; i++) {
    const y = x * 2;
    s += y;
    if (i === 3) x = '1.5';
    else if (i === 7) x = 2;
  }
  return s;
}
{
  let got = 0, want = 0;
  for (let r = 0; r < 300; r++) { got += late(40); want += 2 * 4 + 3 * 4 + 4 * 32; }
  check('a kind that rises along the back edge', got, want);
}

console.log(bad === 0 ? 'ok' : 'FAILED ' + bad);
