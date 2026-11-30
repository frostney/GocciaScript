// ToInt32 of a double in an optimized loop region (a bitwise operand: x | 0, -(x | 0)): past 2^63, and for NaN and
// ±Infinity, the conversion deopts. Its deopt must resume at the instruction that converts, with the frame as it was
// there. Without a frame state of its own it resumed the function at its first instruction, so the loops ran again
// on top of the iterations already done (#2459). Each function is called often enough for the optimizing tier, and
// the out-of-range value comes once its loop region is compiled. ToInt32 (ES2026 §7.1.6) gives 0 for NaN, ±Infinity
// and every multiple of 2^32.
let bad = 0;
function check(what, got, want) { if (!Object.is(got, want)) { bad++; console.log('FAIL', what, got, want); } }

const CALLS = 300;

// the issue's shape: a module constant read in the inner loop of nested counted loops
const C0 = 1 / 0;
let counter = 0;
function nested(p0) {
  let v2 = 5;
  for (let i0 = 0; i0 < 5; i0++) {
    const b0 = (v2 * p0) !== v2;
    for (let i1 = 0; i1 < 4; i1++) {
      const v6 = (-(C0 | 0) > 0) ? -34.435 : ((b0 ? v2 : 0) + (v2 - i0));
      counter = counter + 1;
    }
  }
}
for (let k = 0; k < CALLS; k++) {
  counter = 0;
  nested(k % 3 - 1.5);
  check('nested count ' + k, counter, 20);
}

// each out-of-range value, met only after warm-up, in a function of its own: a template that deopts at every call
// gives up on the optimizing tier, so a function shared by the cases would leave the later ones in baseline code
let count = 0, sum = 0;
const runs = [
  (x) => {
    for (let i = 0; i < 5; i++)
      for (let j = 0; j < 4; j++) {
        sum = sum + (x | 0);
        count = count + 1;
      }
  },
  (x) => {
    for (let i = 0; i < 5; i++)
      for (let j = 0; j < 4; j++) {
        sum = sum + (x | 0);
        count = count + 1;
      }
  },
  (x) => {
    for (let i = 0; i < 5; i++)
      for (let j = 0; j < 4; j++) {
        sum = sum + (x | 0);
        count = count + 1;
      }
  },
  (x) => {
    for (let i = 0; i < 5; i++)
      for (let j = 0; j < 4; j++) {
        sum = sum + (x | 0);
        count = count + 1;
      }
  },
  (x) => {
    for (let i = 0; i < 5; i++)
      for (let j = 0; j < 4; j++) {
        sum = sum + (x | 0);
        count = count + 1;
      }
  },
];
const values = [['Infinity', 1 / 0], ['-Infinity', -1 / 0], ['NaN', 0 / 0], ['2 ** 64', 2 ** 64], ['-(2 ** 70)', -(2 ** 70)]];
for (let c = 0; c < values.length; c++) {
  const [name, value] = values[c];
  const run = runs[c];
  for (let k = 0; k < CALLS; k++) {
    count = 0;
    sum = 0;
    run(k < CALLS - 1 ? k + 0.5 : value);
    check(name + ' count ' + k, count, 20);
    check(name + ' sum ' + k, sum, k < CALLS - 1 ? 20 * k : 0);
  }
}

// a double in range keeps its ToInt32 value in the same compiled code
let wrapped = 0;
const wrap = (x) => { let s = 0; for (let i = 0; i < 4; i++) s = s + (x | 0); return s; };
for (let k = 0; k < CALLS; k++) wrapped = wrap(k < CALLS - 1 ? k + 0.25 : 2 ** 31 + 0.5);
check('in range past int32', wrapped, 4 * -(2 ** 31));

console.log(bad === 0 ? 'ok' : 'FAILED ' + bad);
