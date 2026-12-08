// goccia-flags: --gc-stress
// DefineOwnPropertyV on a BigInt64Array or BigUint64Array over an immutable buffer reads the element with TAGet,
// which allocates a BigInt and can collect. D.Value must stay rooted across that read.
// Requires --gc-stress (supplied by goccia-flags above): without it no collection falls on TAGet and the script
// passes even with the defect.
let bad = 0;
const caseBad = {};
function check(group, label, cond) {
  if (!cond) {
    bad++;
    caseBad[group] = (caseBad[group] || 0) + 1;
    if (caseBad[group] <= 2) console.log('FAIL ' + group + ':', label);
  }
}

const ctors = [
  ['BigInt64Array', BigInt64Array],
  ['BigUint64Array', BigUint64Array],
];
for (let c = 0; c < ctors.length; c++) {
  const typeName = ctors[c][0];
  const Ctor = ctors[c][1];
  for (let round = 0; round < 12; round++) {
    const ab = new ArrayBuffer(16);
    new Ctor(ab)[0] = 9999n;
    const ta = new Ctor(ab.transferToImmutable());
    const x = 41n + BigInt(round % 7);

    let threw = false;
    try {
      Object.defineProperty(ta, '0', { get value() { return x + 1n; } });
    } catch (e) {
      threw = e instanceof TypeError;
    }
    check(typeName + ' Object.defineProperty diff', 'r=' + round, threw && ta[0] === 9999n);

    try {
      const okDiff = Reflect.defineProperty(ta, '0', { get value() { return x + 1n; } });
      check(typeName + ' Reflect.defineProperty diff', 'r=' + round, okDiff === false && ta[0] === 9999n);
    } catch (e) {
      check(typeName + ' Reflect.defineProperty diff', 'threw r=' + round + ': ' + e.name, false);
    }

    const sameBase = 9998n;
    try {
      const okSame = Reflect.defineProperty(ta, '0', { get value() { return sameBase + 1n; } });
      check(typeName + ' Reflect.defineProperty same', 'r=' + round, okSame === true && ta[0] === 9999n);
    } catch (e) {
      check(typeName + ' Reflect.defineProperty same', 'threw r=' + round + ': ' + e.name, false);
    }
  }
}

console.log(bad === 0 ? 'ok' : 'FAILED ' + bad);
