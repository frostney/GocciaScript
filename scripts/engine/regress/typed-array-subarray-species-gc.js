// TypedArray.prototype.subarray: the species lookup can run script code and collect, moving a young backing
// ArrayBuffer before the species constructor runs. TASpeciesCreate must root the argument list across SpeciesCtor.
let sink = null;
const churn = () => {
  for (let i = 0; i < 1500; i++) {
    sink = { i, pad: [i, i, i] };
  }
};

class SubInt32 extends Int32Array {
  static get [Symbol.species]() {
    churn();
    return Int32Array;
  }
}

class SubBigInt64 extends BigInt64Array {
  static get [Symbol.species]() {
    churn();
    return BigInt64Array;
  }
}

let ok = 0;
const rounds = 16;

for (let r = 0; r < rounds; r++) {
  const ta = new SubInt32(4);
  ta[1] = 42 + r;
  ta[2] = 99 + r;
  const sub = ta.subarray(1, 3);
  if (sub.buffer === ta.buffer && sub.byteOffset === 4 && sub.length === 2 && sub[0] === 42 + r && sub[1] === 99 + r) {
    ok++;
  }

  const bta = new SubBigInt64(4);
  bta[1] = BigInt(42 + r);
  bta[2] = BigInt(99 + r);
  const bsub = bta.subarray(1, 3);
  if (bsub.buffer === bta.buffer && bsub.byteOffset === 8 && bsub.length === 2 && bsub[0] === BigInt(42 + r) &&
      bsub[1] === BigInt(99 + r)) {
    ok++;
  }
}

const expected = rounds * 2;
console.log(ok === expected ? "ok" : "FAIL " + (expected - ok) + "/" + expected);
