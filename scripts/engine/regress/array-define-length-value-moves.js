// ArrayDefineLength converts D.Value twice (ES2026 10.4.2.4 ArraySetLength) and must root it across the first
// conversion so a minor collection inside valueOf cannot leave the second conversion reading a moved or reused cell.
// GetOwnPropertyV must also not read its object parameter stale after GetOwnPropertyV0 collects.
// Do not run under --gc-stress: collecting at every allocation tenures the values before the define or lookup, so it
// passes even with the defect.
let sink = null;
const churn = (n) => {
  for (let i = 0; i < n; i++) {
    sink = { i, pad: [i, i + 1, i + 2] };
  }
};

let bad = 0;
const partBad = {};
function check(part, label, cond) {
  if (!cond) {
    bad++;
    partBad[part] = (partBad[part] || 0) + 1;
    if (partBad[part] <= 3) console.log('FAIL part ' + part + ':', label);
  }
}

// 1. Vary nursery occupancy and test all three define forms with explicit GocciaHost.gc() and with allocation churn.
const forms = [
  ['Object.defineProperty', (a, v) => { Object.defineProperty(a, 'length', { value: v }); }],
  ['Reflect.defineProperty', (a, v) => { check(1, 'Reflect return', Reflect.defineProperty(a, 'length', { value: v }) === true); }],
  ['Object.defineProperties', (a, v) => { Object.defineProperties(a, { length: { value: v } }); }],
];

for (let round = 0; round < 32; round++) {
  for (let f = 0; f < forms.length; f++) {
    const name = forms[f][0];
    const define = forms[f][1];

    // Explicit collection inside valueOf, varying nursery fill before allocating v
    if (round % 2 === 0) GocciaHost.gc();
    churn((round % 11) * 7);
    const a1 = [1, 2, 3, 4, 5];
    let calls1 = 0;
    const v1 = {
      valueOf() {
        calls1++;
        GocciaHost.gc();
        churn(round % 5);
        return 3;
      }
    };
    try {
      define(a1, v1);
      check(1, name + ' gc len r=' + round, a1.length === 3 && a1[3] === undefined);
      check(1, name + ' gc calls r=' + round, calls1 === 2);
    } catch (e) {
      check(1, name + ' gc threw r=' + round + ': ' + e.name, false);
    }

    // Allocation-driven minor collection inside valueOf (no explicit gc)
    const a2 = [1, 2, 3, 4, 5];
    let calls2 = 0;
    const v2 = {
      valueOf() {
        calls2++;
        churn(700);
        return 2;
      }
    };
    try {
      define(a2, v2);
      check(1, name + ' churn len r=' + round, a2.length === 2 && a2[2] === undefined);
      check(1, name + ' churn calls r=' + round, calls2 === 2);
    } catch (e) {
      check(1, name + ' churn threw r=' + round + ': ' + e.name, false);
    }
  }
}

// 2. Descriptor value getter returning a fresh object not held by the descriptor object itself.
for (let round = 0; round < 16; round++) {
  GocciaHost.gc();
  churn(round * 3);
  const a = [1, 2, 3, 4, 5];
  let calls = 0;
  try {
    Object.defineProperty(a, 'length', {
      get value() {
        return {
          valueOf() {
            calls++;
            GocciaHost.gc();
            return 2;
          }
        };
      }
    });
    check(2, 'getter value len r=' + round, a.length === 2);
    check(2, 'getter value calls r=' + round, calls === 2);
  } catch (e) {
    check(2, 'getter value threw r=' + round + ': ' + e.name, false);
  }
}

// 3. Another object allocated at v's old nursery slot must not have its valueOf invoked.
{
  const a = [1, 2, 3, 4, 5];
  let vCalls = 0;
  let otherCalls = 0;
  let other = null;
  GocciaHost.gc();
  const v = {
    valueOf() {
      vCalls++;
      GocciaHost.gc();
      other = { valueOf() { otherCalls++; return 3; } };
      return 3;
    }
  };
  try {
    Object.defineProperty(a, 'length', { value: v });
    check(3, 'no stolen valueOf', a.length === 3 && vCalls === 2 && otherCalls === 0 && other !== null);
  } catch (e) {
    check(3, 'no stolen valueOf threw: ' + e.name, false);
  }
}

// 4. Throwing on the first or second valueOf pops roots cleanly.
{
  const a = [1, 2, 3, 4, 5];
  let threw1 = false;
  let calls1 = 0;
  try {
    Object.defineProperty(a, 'length', {
      value: { valueOf() { calls1++; GocciaHost.gc(); throw new Error('first'); } }
    });
  } catch (e) {
    threw1 = e.message === 'first';
  }
  check(4, 'throw first', threw1 && calls1 === 1 && a.length === 5);

  let threw2 = false;
  let calls2 = 0;
  try {
    Object.defineProperty(a, 'length', {
      value: {
        valueOf() {
          calls2++;
          GocciaHost.gc();
          if (calls2 === 2) throw new Error('second');
          return 3;
        }
      }
    });
  } catch (e) {
    threw2 = e.message === 'second';
  }
  check(4, 'throw second', threw2 && calls2 === 2 && a.length === 5);
}

// 5. GetOwnPropertyV must not read its object parameter stale after a Proxy trap collects.
// Allocate a real mapped arguments object (okArgumentsOrd) after collecting in the trap, sweeping equal-stride
// Array padding before the proxy and before mapped() so the arguments object lands at the proxy's old nursery
// address without forging a cell layout.
{
  function mapped(x) {
    return arguments;
  }
  const target = { 0: 'ok' };
  let keep = null;
  let padAfter = 0;
  const handler = {
    getOwnPropertyDescriptor() {
      GocciaHost.gc();
      const pad = padAfter === 0 ? null : new Array(padAfter);
      keep = mapped('STALE');
      if (pad !== null && pad.length === -1) throw new Error('unreachable');
      return { value: 'ok', writable: true, enumerable: true, configurable: true };
    }
  };
  for (let before = 1; before <= 12; before++) {
    for (let after = 1; after <= 4; after++) {
      padAfter = after;
      GocciaHost.gc();
      const pad = new Array(before);
      const p = new Proxy(target, handler);
      try {
        const d = Object.getOwnPropertyDescriptor(p, '0');
        check(5, 'proxy getOwnProp before=' + before + ' after=' + after + ' value=' + d.value, d.value === 'ok');
      } catch (e) {
        check(5, 'proxy getOwnProp threw before=' + before + ' after=' + after + ': ' + e.name, false);
      }
      if (pad.length === -1) throw new Error('unreachable');
    }
  }
  check(5, 'proxy keep', keep !== null && keep[0] === 'STALE');
}

console.log(bad === 0 ? 'ok' : 'FAILED ' + bad);
