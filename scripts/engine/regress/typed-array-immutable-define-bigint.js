// goccia-flags: --gc-stress
// DefineOwnPropertyV on a BigInt64Array or BigUint64Array over an immutable buffer reads the element with TAGet,
// which allocates a BigInt and can collect. D.Value must stay rooted across that read.
let bad = 0;
function check(label, cond) {
  if (!cond) {
    bad++;
    if (bad <= 10) console.log('FAIL', label);
  }
}

const ctors = [BigInt64Array, BigUint64Array];
for (let c = 0; c < ctors.length; c++) {
  const Ctor = ctors[c];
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
    check('Object.defineProperty diff c=' + c + ' r=' + round, threw && ta[0] === 9999n);

    const okDiff = Reflect.defineProperty(ta, '0', { get value() { return x + 1n; } });
    check('Reflect.defineProperty diff c=' + c + ' r=' + round, okDiff === false && ta[0] === 9999n);

    const sameBase = 9998n;
    const okSame = Reflect.defineProperty(ta, '0', { get value() { return sameBase + 1n; } });
    check('Reflect.defineProperty same c=' + c + ' r=' + round, okSame === true && ta[0] === 9999n);
  }
}

console.log(bad === 0 ? 'ok' : 'FAILED ' + bad);
