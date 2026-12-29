// Compiled code calls a compiled function inline (a call site's JitEnter, or the call stub), without the realm switch
// the interpreter's call makes (ES2026 §10.2.1.1 PrepareForOrdinaryCall: the callee's realm). A function of another
// realm called that way ran in the caller's: its global object, its literals' prototypes and its errors' constructors
// were the caller's. With realms, such a call is the interpreter's. Run with goccia --test262 --harness '$262.js'
// (for $262.createRealm), with the JIT at its default threshold and at GOCCIA_JIT_HOT=1. The last line is the result.
// It needs the test262 host, so it is not in scripts/engine/regress (the GC-stress runners run those without it).
// The optimizing tier's part (OInlTargetOf: no other realm's callee inlined) shows only in GOCCIA_OPTLOG's lines
// for globals and reads, which scripts/engine/ci/engine.sh checks.
"use strict";
let bad = 0;
function check(what, got, want) { if (!Object.is(got, want)) { bad++; console.log('FAIL', what, String(got), String(want)); } }

const other = $262.createRealm().global;
other.eval(`
  var who = "other";
  function global(x) { "use strict"; return x > -1 ? globalThis : null; }
  function array(x) { "use strict"; return [x]; }
  function object(x) { "use strict"; return { x }; }
  function read(x) { "use strict"; return who.length + x - x; }
  function field(o) { "use strict"; return o.x; }
  var C = class { #m() { return 1; } access(o) { return o.#m(); } };
`);
globalThis.who = "main";
const { global, array, object, read, field, C } = other;

// called once and called in loops hot enough for both tiers (the optimizing tier inlines a callee it can name)
const N = 3000;
function globals() { let n = 0; for (let i = 0; i < N; i++) if (global(i) === other) n++; return n; }
function arrays() { let n = 0; for (let i = 0; i < N; i++) if (Object.getPrototypeOf(array(i)) === other.Array.prototype) n++; return n; }
function objects() { let n = 0; for (let i = 0; i < N; i++) if (Object.getPrototypeOf(object(i)) === other.Object.prototype) n++; return n; }
function reads() { let s = 0; for (let i = 0; i < N; i++) s += read(i); return s; }
function late() { let caught = null; for (let i = 0; i < N; i++) { try { field(i === N - 1 ? undefined : { x: 1 }); } catch (e) { caught = e; } } return caught; }
const c = new C();
const mine = new (class { #m() {} })();
function brand() { try { c.access(mine); } catch (e) { return e; } return null; }

for (let round = 0; round < 3; round++) {
  check('globalThis once ' + round, global(0), other);
  check('globalThis ' + round, globals(), N);
  check('array literal ' + round, arrays(), N);
  check('object literal ' + round, objects(), N);
  check('global variable ' + round, reads(), 5 * N);
  check('TypeError after warm-up ' + round, Object.getPrototypeOf(late()), other.TypeError.prototype);
  check('private brand check ' + round, Object.getPrototypeOf(brand()), other.TypeError.prototype);
}
console.log(bad === 0 ? 'ok' : 'failed: ' + bad);
