// goccia-flags: --gc-stress --gc-verify
// BigInt64Array/BigUint64Array reduce, reduceRight, includes and indexOf: reading an element allocates a BigInt and
// can run a minor collection, so the rooted accumulator and search value must be read after the element read.
// Each method runs in its own try and reports by itself, so a build that is wrong in one still runs the others.
const rounds = 16;
const len = 16;
const expectedSum = BigInt(len);
let bad = 0;
const part = (name, run) => {
  let wrong = 0;
  let first = "";
  for (let r = 0; r < rounds; r++) {
    const TA = r % 2 === 0 ? BigInt64Array : BigUint64Array;
    try {
      if (!run(TA)) wrong++;
    } catch (e) {
      wrong++;
      if (first === "") first = String(e);
    }
  }
  if (wrong > 0) {
    bad += wrong;
    console.log("FAIL " + name + ": " + wrong + " of " + rounds + (first === "" ? "" : " (" + first + ")"));
  }
};

part("reduce", (TA) => {
  const ta = new TA(len).fill(1n);
  return ta.reduce((acc, v) => ({ sum: acc.sum + v }), { sum: 0n }).sum === expectedSum;
});
part("reduceRight", (TA) => {
  const ta = new TA(len).fill(1n);
  return ta.reduceRight((acc, v) => ({ sum: acc.sum + v }), { sum: 0n }).sum === expectedSum;
});
part("reduce without an initial value", (TA) => {
  const ta = new TA(len).fill(1n);
  return ta.reduce((acc, v) => acc + v) === expectedSum;
});
part("reduceRight without an initial value", (TA) => {
  const ta = new TA(len).fill(1n);
  return ta.reduceRight((acc, v) => acc + v) === expectedSum;
});
part("includes", (TA) => {
  const base = 1000n;
  return new TA([1001n, 2n]).includes(base + 1n) === true && new TA([9999n, 2n]).includes(base + 1n) === false;
});
part("indexOf", (TA) => {
  const base = 1000n;
  return new TA([1001n, 2n]).indexOf(base + 1n) === 0 && new TA([9999n, 2n]).indexOf(base + 1n) === -1;
});

// The stress drivers go by the last line, the i386 step of scripts/engine/ci/platform-test.sh by the exit status.
if (bad !== 0) throw new Error("FAILED " + bad);
console.log("ok");
