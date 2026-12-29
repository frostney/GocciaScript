// a loop compiled inside an inner catch or finally block that throws to an outer handler: the outer handler reads
// the locals the loop wrote last (#3737). The locals below are read in the outer handler only, after a throw from
// an embedded property read, from an inlined callee and after a guard's exit to the baseline, one to three
// handlers deep, in functions and generators. inFinally (a finally block entered without a throw is no handler) and
// tryInCatch (its region ends at the loop's try) gave the right values before too: they are here for the other side
let bad = 0;
function check(what, got, want) { if (!Object.is(got, want)) { bad++; console.log('FAIL', what, got, want); } }
const ok = { x: { y: 1 } }, no = { x: null };

function inCatch(n, o) {
  let acc = 0;
  try {
    try { throw 1; } catch (e) {
      for (let i = 0; i < n; i++) { acc += i; if (i === n - 1) acc += o.x.y; }
    }
  } catch (e) { return acc; }
  return -1;
}
function inFinally(n, o) {
  let acc = 0;
  try {
    try { acc = 0; } finally {
      for (let i = 0; i < n; i++) { acc += i; if (i === n - 1) acc += o.x.y; }
    }
  } catch (e) { return acc; }
  return -1;
}
function inFinallyThrown(n, o) {
  let acc = 0;
  try {
    try { throw 1; } finally {
      for (let i = 0; i < n; i++) { acc += i; if (i === n - 1) acc += o.x.y; }
    }
  } catch (e) { return e === 1 ? -1 : acc; }
}
function threeDeep(n, o) {
  let acc = 0;
  try {
    try { throw 1; } catch (e) {
      try { throw 2; } catch (f) {
        try { throw 3; } finally {
          for (let i = 0; i < n; i++) { acc += i; if (i === n - 1) acc += o.x.y; }
        }
      }
    }
  } catch (e) { return e === 3 ? -1 : acc; }
}
// the inner handler's loop has a try of its own, which its throw leaves through
function tryInCatch(n, o) {
  let acc = 0, seen = 0;
  try {
    try { throw 1; } catch (e) {
      for (let i = 0; i < n; i++) { try { acc += i; if (i === n - 1) acc += o.x.y; } finally { seen += 2; } }
    }
  } catch (e) { return acc + seen; }
  return -1;
}
// a double, a string and an object
function kinds(n, o) {
  let d = 0.5, s = '', last = null;
  try {
    try { throw 1; } catch (e) {
      for (let i = 0; i < n; i++) { d += i; s = 's' + i; last = { v: i }; if (i === n - 1) d += o.x.y; }
    }
  } catch (e) { return d + ':' + s + ':' + last.v; }
  return '';
}
function read(o, k) { const t = o.x; return t.y + k; }
function callee(n, o) {
  let acc = 0;
  try {
    try { throw 1; } catch (e) {
      for (let i = 0; i < n; i++) { acc += i; if (i === n - 1) acc += read(o, i); }
    }
  } catch (e) { return acc; }
  return -1;
}
// add sees a string for the first time in the last iteration: compiled code leaves for the baseline, and the throw
// comes from there
function leaves(n, o, v) {
  let acc = 0, t = 0, last = -1;
  try {
    try { throw 1; } catch (e) {
      for (let i = 0; i < n; i++) { acc += i; last = i; t = i === n - 1 ? v + i : i + 1; if (i === n - 1) t += o.x.y; }
    }
  } catch (e) { return acc + ':' + t + ':' + last; }
  return -1;
}
function* gen(n, o) {
  let acc = 0;
  try {
    try { throw 1; } catch (e) {
      for (let i = 0; i < n; i++) { acc += i; if (i === n - 1) acc += o.x.y; }
      yield 0;
    }
  } catch (e) { return acc; }
}

const sum = n => (n * (n - 1)) / 2;
const cases = [
  ['catch', inCatch, sum], ['finally', inFinally, sum], ['finally of a throw', inFinallyThrown, sum],
  ['three deep', threeDeep, sum], ['try in catch', tryInCatch, n => sum(n) + 2 * n],
  ['kinds', kinds, n => (sum(n) + 0.5) + ':s' + (n - 1) + ':' + (n - 1)], ['callee', callee, sum],
  ['leaves', leaves, n => sum(n) + ':a' + (n - 1) + ':' + (n - 1), 'a'],
  ['generator', (n, o) => gen(n, o).next().value, sum],
];
for (const [name, f, want, v] of cases) {
  for (let k = 0; k < 400; k++) f(50 + (k % 7), ok, 1);
  for (let k = 0; k < 20; k++) check(name, f(50 + (k % 7), no, v), want(50 + (k % 7)));
}
console.log(bad === 0 ? 'ok' : 'FAILED ' + bad);
