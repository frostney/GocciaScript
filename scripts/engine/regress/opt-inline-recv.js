// An optimized loop that inlines small callees: their element and length receivers have no value in the frame when
// the region compiles, so they are speculated as arrays and guarded; a callee whose only other call is a thrown
// error (throw new RangeError(...)) still counts as inlinable. After warm-up the same code is given strings, typed
// arrays, plain objects with a length, arrays with holes and inherited elements, and the input that throws.
let bad = 0;
function check(what, got, want) { if (!Object.is(got, want)) { bad++; console.log('FAIL', what, got, want); } }

function at(a, i) { return a[i]; }
function len(a) { return a.length; }
function setAt(a, i, v) { a[i] = v; }
function pick(a, i) { if (i >= a.length) throw new RangeError('index ' + i + ' past ' + a.length); return a[i]; }

function sumAt(a) { let s = 0; for (let i = 0; i < len(a); i++) s += at(a, i); return s; }
function fill(a, n) { for (let i = 0; i < n; i++) setAt(a, i, i * 2); return a; }
function pickAll(a, n) { let s = 0; for (let i = 0; i < n; i++) s += pick(a, i); return s; }

const arr = Array.from({ length: 100 }, (_, i) => i);
let r = 0;
for (let k = 0; k < 300; k++) r += sumAt(arr);
check('array sum', r, 300 * 4950);
for (let k = 0; k < 300; k++) r = fill([], 50).length;
check('array fill', r, 50);
r = 0;
for (let k = 0; k < 300; k++) r += pickAll(arr, 100);
check('pick sum', r, 300 * 4950);

// the same compiled code with receivers that are not arrays
check('string', sumAt('12345'), '012345');
check('typed array', sumAt(new Int32Array([1, 2, 3, 4])), 10);
check('array-like', sumAt({ length: 3, 0: 5, 1: 6, 2: 7 }), 18);
const holey = [1, , 3];
Array.prototype[1] = 40;
check('inherited element', sumAt(holey), 44);
delete Array.prototype[1];
check('hole read', sumAt([1, , 3]), NaN);
const obj = fill({}, 3);
check('fill object', JSON.stringify(obj), '{"0":0,"1":2,"2":4}');
const ta = fill(new Float64Array(4), 4);
check('fill typed array', ta.join(), '0,2,4,6');
const frozen = Object.freeze([9, 9, 9]);
try { fill(frozen, 3); } catch (e) { /* a strict caller's TypeError */ }
check('fill frozen', frozen.join(), '9,9,9');
let msg = 'none';

// the thrown path of the inlined callee
try { pickAll(arr, 101); } catch (e) { msg = e.constructor.name + ': ' + e.message; }
check('pick past the end', msg, 'RangeError: index 100 past 100');
check('pick string', pickAll('abc', 3), '0abc');
msg = 'none';
try { pickAll({ length: 1, 0: 1 }, 2); } catch (e) { msg = e.message; }
check('pick object past the end', msg, 'index 1 past 1');
r = 0;
for (let k = 0; k < 300; k++) r += pickAll(arr, 100);
check('pick sum again', r, 300 * 4950);

console.log(bad === 0 ? 'ok' : 'FAILED ' + bad);
