// new Array(...) in compiled code runs Array_Ctor as a plain native call: each argument form, the RangeError of an
// invalid length, a subclass, and a script's own Array global must behave as through Construct (ES2026 23.1.1.1).
let bad = 0;
function check(what, got, want) { if (!Object.is(got, want)) { bad++; console.log('FAIL', what, got, want); } }
function errName(f) { try { f(); return 'none'; } catch (e) { return e.constructor.name; } }

function make(n) { return new Array(n); }
function make2(a, b) { return new Array(a, b); }
function make0() { return new Array(); }

let total = 0;
for (let k = 0; k < 3000; k++) total += make(k % 7).length + make2(k, 1).length + make0().length;
// k % 7 over 3000 calls: 428 full cycles of 0..6 (21 each) and 0..3
check('lengths', total, 428 * 21 + 6 + 3000 * 2);

const a = make(3);
check('holes', a.hasOwnProperty(0), false);
check('length 3', a.length, 3);
check('prototype', Object.getPrototypeOf(a), Array.prototype);
check('constructor', a.constructor, Array);
check('one string', JSON.stringify(make('3')), '["3"]');
check('two values', JSON.stringify(make2(1.5, 'x')), '[1.5,"x"]');
check('2.5', errName(() => make(2.5)), 'RangeError');
check('-1', errName(() => make(-1)), 'RangeError');
check('2^32', errName(() => make(2 ** 32)), 'RangeError');
check('NaN', errName(() => make(NaN)), 'RangeError');
check('2^32 - 1', make(2 ** 32 - 1).length, 2 ** 32 - 1);

class List extends Array {}
function makeList(n) { return new List(n); }
let lists = 0;
for (let k = 0; k < 3000; k++) lists += makeList(2).length;
check('subclass lengths', lists, 6000);
check('subclass prototype', Object.getPrototypeOf(makeList(1)), List.prototype);

// a script's own Array global: make reads the global again
const Original = Array;
globalThis.Array = class { constructor(n) { this.made = n; } };
check('replaced global', make(4).made, 4);
globalThis.Array = Original;
check('restored global', make(4).length, 4);

console.log(bad === 0 ? 'ok' : 'FAILED ' + bad);
