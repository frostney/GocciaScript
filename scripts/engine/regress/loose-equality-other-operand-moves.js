// Loose equality (== and !=) converts an object operand through ToPrimitive (valueOf, toString or Symbol.toPrimitive),
// which runs script code and can trigger a minor collection. The other operand, when allocated at run time (a fresh
// string or BigInt in the nursery), must be rooted across the conversion in both operand orders, and the root must be
// popped when the conversion throws.
let sink = null;
const churn = () => {
  for (let i = 0; i < 400; i++) {
    sink = { i, pad: [i, i + 1, i + 2] };
  }
};

const freshString = (head, tail) => head + tail;
const freshBigInt = (base, delta) => base + delta;

const valueOfBox = (v) => ({ valueOf() { churn(); return v; } });
const toStringBox = (v) => ({ toString() { churn(); return v; } });
const toPrimitiveBox = (v) => ({ [Symbol.toPrimitive]() { churn(); return v; } });

let bad = 0;
function check(label, cond) {
  if (!cond) {
    bad++;
    if (bad <= 8) console.log('FAIL', label);
  }
}

for (let k = 0; k < 10; k++) {
  const s = 's' + k;
  const b = BigInt(k) + 100000000000000000000n;

  check('valueOf o == s', valueOfBox(s) == freshString('s', '' + k));
  check('valueOf s == o', freshString('s', '' + k) == valueOfBox(s));
  check('valueOf o != s', !(valueOfBox(s) != freshString('s', '' + k)));
  check('valueOf s != o', !(freshString('s', '' + k) != valueOfBox(s)));

  check('toString o == s', toStringBox(s) == freshString('s', '' + k));
  check('toString s == o', freshString('s', '' + k) == toStringBox(s));
  check('toString o != s', !(toStringBox(s) != freshString('s', '' + k)));
  check('toString s != o', !(freshString('s', '' + k) != toStringBox(s)));

  check('toPrimitive o == s', toPrimitiveBox(s) == freshString('s', '' + k));
  check('toPrimitive s == o', freshString('s', '' + k) == toPrimitiveBox(s));
  check('toPrimitive o != s', !(toPrimitiveBox(s) != freshString('s', '' + k)));
  check('toPrimitive s != o', !(freshString('s', '' + k) != toPrimitiveBox(s)));

  check('valueOf o == b', valueOfBox(b) == freshBigInt(BigInt(k), 100000000000000000000n));
  check('valueOf b == o', freshBigInt(BigInt(k), 100000000000000000000n) == valueOfBox(b));
  check('valueOf o != b', !(valueOfBox(b) != freshBigInt(BigInt(k), 100000000000000000000n)));
  check('valueOf b != o', !(freshBigInt(BigInt(k), 100000000000000000000n) != valueOfBox(b)));

  check('toString o == b', toStringBox(String(b)) == freshBigInt(BigInt(k), 100000000000000000000n));
  check('toString b == o', freshBigInt(BigInt(k), 100000000000000000000n) == toStringBox(String(b)));
  check('toString o != b', !(toStringBox(String(b)) != freshBigInt(BigInt(k), 100000000000000000000n)));
  check('toString b != o', !(freshBigInt(BigInt(k), 100000000000000000000n) != toStringBox(String(b))));

  check('toPrimitive o == b', toPrimitiveBox(b) == freshBigInt(BigInt(k), 100000000000000000000n));
  check('toPrimitive b == o', freshBigInt(BigInt(k), 100000000000000000000n) == toPrimitiveBox(b));
  check('toPrimitive o != b', !(toPrimitiveBox(b) != freshBigInt(BigInt(k), 100000000000000000000n)));
  check('toPrimitive b != o', !(freshBigInt(BigInt(k), 100000000000000000000n) != toPrimitiveBox(b)));
}

const thrower = { valueOf() { churn(); throw new Error('boom'); } };
let threwLeft = false;
let threwRight = false;
const outerLeft = {
  valueOf() {
    try { thrower == freshString('x', '1'); } catch (e) { threwLeft = e.message === 'boom'; }
    churn();
    return 'ok1';
  }
};
const outerRight = {
  valueOf() {
    try { freshBigInt(1n, 2n) == thrower; } catch (e) { threwRight = e.message === 'boom'; }
    churn();
    return 'ok2';
  }
};
check('throw unwind left', outerLeft == freshString('o', 'k1'));
check('throw unwind left threw', threwLeft);
check('throw unwind right', freshString('o', 'k2') == outerRight);
check('throw unwind right threw', threwRight);

console.log(bad === 0 ? 'ok' : 'FAILED ' + bad);
