// a loop around an array pattern with a hole gets an optimized region, as it does without the hole (#3902); CI counts the
// four functions and their regions in GOCCIA_OPTLOG's lines
const pair = [1, 2];
let bad = 0;
function check(what, got, want) { if (got !== want) { bad++; console.log('FAIL', what, got, want); } }

function byDefault(n) {
  let s = 0;
  for (let i = 0; i < n; i++) { const [, b = 1] = pair; for (let k = 0; k < 50; k++) s = (s + k * b) | 0; }
  return s;
}
function byAssignment(n) {
  let s = 0, b = 0;
  for (let i = 0; i < n; i++) { [, b] = pair; for (let k = 0; k < 50; k++) s = (s + k * b) | 0; }
  return s;
}
function byRest(n) {
  let s = 0;
  for (let i = 0; i < n; i++) { const [, ...r] = pair; for (let k = 0; k < 50; k++) s = (s + k * r.length) | 0; }
  return s;
}
function byTwoHoles(n) {
  let s = 0, b = 0;
  for (let i = 0; i < n; i++) { [, , b = 2] = pair; for (let k = 0; k < 50; k++) s = (s + k * b) | 0; }
  return s;
}
for (let r = 0; r < 20; r++) {
  check('default', byDefault(500), 1225000);
  check('assignment', byAssignment(500), 1225000);
  check('rest', byRest(500), 612500);
  check('two holes', byTwoHoles(500), 1225000);
}
console.log(bad ? 'bad' : 'ok');
