// The optimizing tier folds typeof of a known kind and strict comparisons of known strings. A register that is a
// number or a string constant on one way into a join and anything on another must not be folded: the join is only
// known once every way in has been seen (#2578). Each function is called often enough for the optimizing tier.
let bad = 0;
function check(what, got, want) { if (!Object.is(got, want)) { bad++; console.log('FAIL', what, got, want); } }

const a = [1, undefined, 3, undefined, 5, 6, undefined];

// #2578: p is an int on one way in and undefined on the other (q set on that way)
function undefCount(n) {
  let s = 0;
  for (let i = 0; i < n; i++) {
    let p; let q;
    if (a[i % 7] === undefined) { p = 1; } else { q = 2; }
    s += (typeof p === "undefined" ? 1 : 0);
  }
  return s;
}
for (let k = 0; k < 5; k++) check('typeof undefined ' + k, undefCount(7000), 4000);

// a value renamed to a string constant on some ways, kept as it is on the others, then compared (Intl's coData)
function rename(c) {
  if (c === "phonebook") return "phonebk";
  if (c === "traditional") return "trad";
  return c;
}
function keep(list) {
  const r = [];
  for (let i = 0; i < list.length; i++) {
    const c = rename(list[i]);
    if (c !== "standard" && c !== "search") r.push(c);
  }
  return r.join();
}
const names = ["standard", "phonebook", "search", "emoji", "traditional", "search", "eor"];
for (let k = 0; k < 3000; k++) check('rename ' + k, keep(names), 'phonebk,emoji,trad,eor');

// typeof of a join of a number and a string
function kinds(n) {
  let s = '';
  for (let i = 0; i < n; i++) {
    let v = i;
    if (i % 3 === 0) v = 'x' + i;
    s += typeof v === "number" ? 'n' : 's';
  }
  return s;
}
for (let k = 0; k < 300; k++) check('kinds ' + k, kinds(9), 'snnsnnsnn');

// a fold that holds: typeof of a loop counter
function counted(n) { let s = 0; for (let i = 0; i < n; i++) { if (typeof i === "number") s += 1; else s += 100; } return s; }
for (let k = 0; k < 5; k++) check('counted ' + k, counted(5000), 5000);

console.log(bad === 0 ? 'ok' : 'FAILED ' + bad);
