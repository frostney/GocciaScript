// an optimized region tests a tagged value's truthiness for a pointer first where the baseline's test met objects and
// never undefined or null (else the constants first): once compiled either way, every kind of value must still test
// as JavaScript says, objects, strings (empty or not), ints (0 or not), doubles (0, -0, NaN or not), booleans, null
// and undefined
let bad = 0;
function check(what, got, want) { if (!Object.is(got, want)) { bad++; console.log('FAIL', what, got, want); } }

const OBJS = [{ v: 1 }, { v: 2 }, [3], function f() {}];
const MIXED = [{ v: 1 }, null, { v: 2 }, undefined];
function count(xs, n) { let c = 0; for (let i = 0; i < n; i++) { if (xs[i & 3]) c++; } return c; }
function countNot(xs, n) { let c = 0; for (let i = 0; i < n; i++) { if (!xs[i & 3]) c++; } return c; }
const OTHERS = [
  ['null', null, 0], ['undefined', undefined, 0], ['false', false, 0], ['true', true, 1], ['0', 0, 0], ['7', 7, 1],
  ['-1', -1, 1], ['0.0', 0.5 - 0.5, 0], ['-0', -0, 0], ['NaN', NaN, 0], ['1.5', 1.5, 1], ['""', '', 0],
  ['"a"', 'a', 1], ['obj', { v: 3 }, 1], ['arr', [], 1]
];
// warm up on objects alone (pointer first) and on objects mixed with null and undefined (constants first)
for (let r = 0; r < 300; r++) {
  if (count(OBJS, 100) !== 100) { check('objs ' + r, count(OBJS, 100), 100); break; }
  if (countNot(OBJS, 100) !== 0) { check('objs not ' + r, countNot(OBJS, 100), 0); break; }
  if (count(MIXED, 100) !== 50) { check('mixed ' + r, count(MIXED, 100), 50); break; }
}
// then every kind of value through the compiled tests, each over all four slots
for (const [name, v, truthy] of OTHERS) {
  const xs = [v, v, v, v];
  check('count ' + name, count(xs, 100), truthy * 100);
  check('countNot ' + name, countNot(xs, 100), (1 - truthy) * 100);
  check('objs again after ' + name, count(OBJS, 100), 100);
}
console.log(bad === 0 ? 'ok' : 'bad ' + bad);
