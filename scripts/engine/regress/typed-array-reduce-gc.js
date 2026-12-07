// goccia-flags: --gc-stress --gc-verify
// BigInt64Array/BigUint64Array reduce, reduceRight, includes and indexOf: reading an element allocates a BigInt and
// can run a minor collection, so the rooted accumulator and search value must be read after the element read.
let ok = 0;
const rounds = 16;
const len = 16;
const expectedSum = BigInt(len);
for (let r = 0; r < rounds; r++) {
  const TA = r % 2 === 0 ? BigInt64Array : BigUint64Array;
  const ta = new TA(len).fill(1n);
  const left = ta.reduce((acc, v) => ({ sum: acc.sum + v }), { sum: 0n });
  const right = ta.reduceRight((acc, v) => ({ sum: acc.sum + v }), { sum: 0n });
  const leftNoInit = ta.reduce((acc, v) => acc + v);
  const rightNoInit = ta.reduceRight((acc, v) => acc + v);

  const present = new TA([1001n, 2n]);
  const absent = new TA([9999n, 2n]);
  const base = 1000n;
  const incPresent = present.includes(base + 1n);
  const incAbsent = absent.includes(base + 1n);
  const idxPresent = present.indexOf(base + 1n);
  const idxAbsent = absent.indexOf(base + 1n);

  if (left.sum === expectedSum && right.sum === expectedSum &&
      leftNoInit === expectedSum && rightNoInit === expectedSum &&
      incPresent === true && incAbsent === false &&
      idxPresent === 0 && idxAbsent === -1) {
    ok++;
  }
}
console.log(ok === rounds ? "ok" : "FAIL " + (rounds - ok));
