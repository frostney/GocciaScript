// o[k] = v and o.name = v evaluate o before k and v (13.15.2): a store whose base is a local reads it from its own
// register only where nothing evaluated after it can reassign it. The key or the value assigning the local itself,
// a closure (made before, in a loop, or a getter's) assigning it during the key's or value's evaluation, and a hot
// loop of stores whose key is computed, all store into the object the base held first
let bad = 0;
function check(what, got, want) { if (!Object.is(got, want)) { bad++; console.log('FAIL', what, got, want); } }

// the key writes the base (a function with no closures)
function keyWrites() {
  let o = [0, 0];
  const first = o, p = [0, 0];
  o[(o = p, 1)] = 5;
  return [first[1], p[1], o === p].join();
}
check('key writes the base', keyWrites(), '5,0,true');

// the value writes the base
function valueWrites() {
  let o = [0, 0];
  const first = o, p = [0, 0];
  let k = 0;
  o[k + 1] = (o = p, 7);
  return [first[1], p[1], o === p].join();
}
check('value writes the base', valueWrites(), '7,0,true');

// a named property: the value writes the base
function namedWrites() {
  let o = { x: 0 };
  const first = o, p = { x: 0 };
  o.x = (o = p, 3);
  return [first.x, p.x].join();
}
check('named value writes the base', namedWrites(), '3,0');

// a closure in the function reassigns the base while the key converts (valueOf)
function closureKey() {
  let o = [0, 0];
  const first = o, p = [0, 0];
  const k = { valueOf() { o = p; return 1; } };
  let one = 0;
  o[k + one] = 9;
  return [first[1], p[1]].join();
}
check('closure reassigns the base in the key', closureKey(), '9,0');

// the closure is made after the store, on an earlier pass of a loop
function closureLater() {
  let o = [0, 0, 0];
  const firsts = [], p = [0, 0, 0];
  let k = 0;
  for (let r = 0; r < 3; r++) {
    firsts.push(o);
    o[k + 1] = r + 1;
    k = { valueOf() { o = p; return 0; } };
  }
  return [firsts[0][1], firsts[1][1], firsts[2][1], p[1]].join();
}
check('closure made later reassigns the base', closureLater(), '2,2,3,3');

// a getter the value calls reassigns the base through a closure
function getterValue() {
  let o = [0, 0];
  const first = o, p = [0, 0];
  const src = { get v() { o = p; return 4; } };
  let k = 0;
  o[k + 1] = src.v;
  return [first[1], p[1]].join();
}
check('getter reassigns the base in the value', getterValue(), '4,0');

// a hot loop of stores with computed keys into a typed array and an array (no closures: own registers)
function fill(line, arr, n) {
  let li = 0;
  for (let j = 0; j < n; j++) {
    line[li] = j;
    line[li + 1] = j * 2;
    line[li + 2] = j * 3;
    arr[li + 3 - 3] = j;
    li += 3;
  }
  return li;
}
for (let r = 0; r < 300; r++) {
  const line = new Float64Array(60), arr = new Array(60).fill(0);
  const li = fill(line, arr, 20);
  let s = 0;
  for (let i = 0; i < 60; i++) s += line[i];
  if (li !== 60 || s !== 6 * 190) check('fill ' + r, [li, s].join(), '60,1140');
  if (arr[57] !== 19) check('fill arr ' + r, arr[57], 19);
}
console.log(bad === 0 ? 'ok' : 'bad ' + bad);
