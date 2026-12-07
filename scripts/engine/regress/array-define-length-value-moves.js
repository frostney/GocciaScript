// ArrayDefineLength converts D.Value twice (ES2026 10.4.2.4 ArraySetLength) and must root it across the first
// conversion so a minor collection inside valueOf cannot leave the second conversion reading a moved or reused cell.
// GetOwnPropertyV must also not read its object parameter stale after GetOwnPropertyV0 collects.
let sink = null;
const churn = (n) => {
  for (let i = 0; i < n; i++) {
    sink = { i, pad: [i, i + 1, i + 2] };
  }
};

let bad = 0;
function check(label, cond) {
  if (!cond) {
    bad++;
    if (bad <= 10) console.log('FAIL', label);
  }
}

// 1. Vary nursery occupancy and test all three define forms with explicit GocciaHost.gc() and with allocation churn.
const forms = [
  ['Object.defineProperty', (a, v) => { Object.defineProperty(a, 'length', { value: v }); }],
  ['Reflect.defineProperty', (a, v) => { check('Reflect return', Reflect.defineProperty(a, 'length', { value: v }) === true); }],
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
      check(name + ' gc len r=' + round, a1.length === 3 && a1[3] === undefined);
      check(name + ' gc calls r=' + round, calls1 === 2);
    } catch (e) {
      check(name + ' gc threw r=' + round + ': ' + e.name, false);
    }

    // Allocation-driven minor collection inside valueOf (no explicit gc)
    const a2 = [1, 2, 3, 4, 5];
    let calls2 = 0;
    const v2 = {
      valueOf() {
        calls2++;
        churn(400);
        return 2;
      }
    };
    try {
      define(a2, v2);
      check(name + ' churn len r=' + round, a2.length === 2 && a2[2] === undefined);
      check(name + ' churn calls r=' + round, calls2 === 2);
    } catch (e) {
      check(name + ' churn threw r=' + round + ': ' + e.name, false);
    }
  }
}

// 2. Descriptor value getter returning a fresh object not held by the descriptor object itself.
for (let round = 0; round < 16; round++) {
  GocciaHost.gc();
  churn(round * 3);
  const a = [1, 2, 3, 4, 5];
  let calls = 0;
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
  check('getter value len r=' + round, a.length === 2);
  check('getter value calls r=' + round, calls === 2);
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
  Object.defineProperty(a, 'length', { value: v });
  check('no stolen valueOf', a.length === 3 && vCalls === 2 && otherCalls === 0 && other !== null);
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
  check('throw first', threw1 && calls1 === 1 && a.length === 5);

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
  check('throw second', threw2 && calls2 === 2 && a.length === 5);
}

// 5. GetOwnPropertyV must not read its object parameter stale after a Proxy trap collects.
{
  let one = '';
  for (let w = 0; w < 32; w++) {
    if (w === 2) one += '\u0006';
    else if (w === 20) one += '\u0001';
    else if (w === 23) one += '\ufffb';
    else if (w === 29) one += '\u0016';
    else one += '\u0000';
  }
  const template = one + one + one + one;
  const target = { 0: 'ok' };
  let keep = '';
  const handler = {
    getOwnPropertyDescriptor() {
      GocciaHost.gc();
      keep = template + '\u0000';
      return { value: 'ok', writable: true, enumerable: true, configurable: true };
    }
  };
  for (let pad = 0; pad < 10; pad++) {
    GocciaHost.gc();
    const filler = pad === 0 ? null : 'a'.repeat(pad * 4) + 'b';
    const p = new Proxy(target, handler);
    const d = Object.getOwnPropertyDescriptor(p, '0');
    check('proxy getOwnProp pad=' + pad, d.value === 'ok' && (filler === null || filler.length > 0));
  }
  check('proxy keep', keep.length === template.length + 1);
}

console.log(bad === 0 ? 'ok' : 'FAILED ' + bad);
