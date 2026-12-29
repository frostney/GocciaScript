// a region that ends inside a for-of loop's body (at its try) has no back edge: a local the loop does not read is
// live in it only for the exit the iterator's end takes, which runs after the embedded iterator step's call. The
// local must not wait for that exit in a register the call overwrites (#3853)
let bad = 0;
function check(what, got, want) { if (!Object.is(got, want)) { bad++; if (bad < 20) console.log('FAIL', what, got, want); } }
const list = [3, 1, 4, 1, 5];

function int(n, list) {
  let v = 0, last = 2, half = 0;
  for (const x of list) {
    half = v * 0.5;
    try { last = n; } catch (e) {}
    v = (v * 3 + x) % 1009;
  }
  return last + ',' + half;
}
function double(n, list) {
  let v = 0, last = 0.25, half = 0;
  for (const x of list) {
    half = v * 0.5;
    try { last = n; } catch (e) {}
    v = (v * 3 + x) % 1009;
  }
  return last + ',' + half;
}
function several(n, list) {
  let v = 0, half = 0, a = 1, b = 2, c = 3, d = 4;
  for (const x of list) {
    half = v * 0.5;
    try { a = n; b = n + 1; c = n + 2; d = n + 3; } catch (e) {}
    v = (v * 3 + x) % 1009;
  }
  return [a, b, c, d, half].join();
}
// the values are the function's parameters, which nothing in the loop reads or writes
function untouched(list, p, q, r) {
  let v = 0, half = 0, t = 0;
  for (const x of list) {
    half = v * 0.5;
    try { t = x; } catch (e) {}
    v = (v * 3 + x) % 1009;
  }
  return [p, q, r, t, half].join();
}
for (let k = 0; k < 4000; k++) {
  check('int', int(6, list), '6,51.5');
  check('double', double(6.75, list), '6.75,51.5');
  check('several', several(6, list), '6,7,8,9,51.5');
  check('untouched', untouched(list, k, 2.5, 7), k + ',2.5,7,5,51.5');
}
console.log(bad === 0 ? 'ok' : 'FAILED ' + bad);
