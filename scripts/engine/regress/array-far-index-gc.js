// goccia-flags: --gc-stress
// SetOnObjectOk called AddProperty(O, Key, V, pfDefault) before updating an array's sparse length
// (ArraySetLengthSparse) or element guard (ofElemGuard): because arrays start with InlineCap = 0 and
// Overflow = nil, adding the first far index (or growing Overflow past 4 slots) allocates a new
// ValueArray and can trigger a minor collection, moving a young array out of the nursery. Writing
// ofBigLen / Aux2 to the stale nursery copy left the live array with its old length (0 or the dense
// count), so truncating arr.length skipped ArrayDropShapeIndices and left the far element readable
// (and under --gc-stress without --gc-verify faulted when the new Overflow array overwrote stale O).
// Prints each part and ok last; exits non-zero if any part fails.

const FAR = 2 ** 30;
let bad = 0;

function report(name, errs) {
  if (errs === 0) {
    console.log("part " + name + ": ok");
  } else {
    bad++;
    console.log("part " + name + ": FAIL (" + errs + ")");
  }
}

let sink = null;
function sweep(fn) {
  for (let p = 0; p < 2; p++) {
    for (let i = 0; i < p; i++) sink = [i, 1, 2, 3];
    fn();
  }
}

// Part 1: strict-mode arr[2 ** 30] = "far"; arr.length = 10
(function () {
  "use strict";
  let errs = 0;
  sweep(function () {
    const arr = [];
    arr[FAR] = "far";
    if (arr.length !== FAR + 1) errs++;
    arr.length = 10;
    if (arr.length !== 10 || arr[FAR] !== undefined) errs++;
  });
  report("strict-length-truncation", errs);
})();

// Part 2: non-strict arr[2 ** 30] = "far"; arr.length = 10
(function () {
  let errs = 0;
  sweep(function () {
    const arr = [];
    arr[FAR] = "far";
    if (arr.length !== FAR + 1) errs++;
    arr.length = 10;
    if (arr.length !== 10 || arr[FAR] !== undefined) errs++;
  });
  report("sloppy-length-truncation", errs);
})();

// Part 3: Object.defineProperty and Reflect.defineProperty on length
(function () {
  "use strict";
  let errs = 0;
  sweep(function () {
    const a = [];
    a[FAR] = "far";
    Object.defineProperty(a, "length", { value: 10 });
    if (a.length !== 10 || a[FAR] !== undefined) errs++;

    const b = [];
    b[FAR] = "far";
    if (!Reflect.defineProperty(b, "length", { value: 10 })) errs++;
    if (b.length !== 10 || b[FAR] !== undefined) errs++;
  });
  report("define-property-length", errs);
})();

// Part 4: Reflect.set on length
(function () {
  "use strict";
  let errs = 0;
  sweep(function () {
    const arr = [];
    arr[FAR] = "far";
    if (!Reflect.set(arr, "length", 10)) errs++;
    if (arr.length !== 10 || arr[FAR] !== undefined) errs++;
  });
  report("reflect-set-length", errs);
})();

// Part 5: dense elements + far index, and length = 0
(function () {
  "use strict";
  let errs = 0;
  sweep(function () {
    const a = [1, 2, 3];
    a[FAR] = "far";
    if (a.length !== FAR + 1) errs++;
    a.length = 10;
    if (a.length !== 10 || a[0] !== 1 || a[2] !== 3 || a[FAR] !== undefined) errs++;

    const b = [];
    b[FAR] = "far";
    b.length = 0;
    if (b.length !== 0 || b[FAR] !== undefined) errs++;
  });
  report("dense-plus-far-and-length-zero", errs);
})();

// Part 6: Array.prototype methods (pop, shift, splice, fill with length change)
(function () {
  "use strict";
  let errs = 0;
  sweep(function () {
    const a = [];
    a[FAR] = "far";
    if (a.pop() !== "far" || a.length !== FAR || a[FAR] !== undefined) errs++;

    const b = ["h"];
    b[FAR] = "far";
    if (b.shift() !== "h" || b.length !== FAR || b[FAR - 1] !== "far" || b[FAR] !== undefined) errs++;

    const c = [];
    c[FAR] = "far";
    const removed = c.splice(FAR, 1);
    if (removed.length !== 1 || removed[0] !== "far" || c.length !== FAR || c[FAR] !== undefined) errs++;

    const d = [];
    d[FAR] = "init";
    d.fill("x", { valueOf: function () { d.length = 5; return FAR; } }, FAR + 1);
    if (d.length !== FAR + 1 || d[FAR] !== "x") errs++;
    d.length = 10;
    if (d.length !== 10 || d[FAR] !== undefined) errs++;
  });
  report("array-proto-pop-shift-splice-fill", errs);
})();

// Part 7: Overflow growth past 4 slots and non-configurable far index (strict + sloppy)
(function () {
  let errs = 0;
  const pinnedDesc = { value: "pinned", writable: true, enumerable: true, configurable: false };
  sweep(function () {
    // 5 far indices: 1st allocates Overflow(4), 5th grows Overflow 4 -> 8
    const a = [];
    a[FAR] = 1;
    if (a.length !== FAR + 1) errs++;
    a[FAR + 1] = 2;
    a[FAR + 2] = 3;
    a[FAR + 3] = 4;
    a[FAR + 4] = 5;
    if (a.length !== FAR + 5) errs++;
    a.length = FAR + 2;
    if (a.length !== FAR + 2 || a[FAR + 1] !== 2 || a[FAR + 2] !== undefined || a[FAR + 4] !== undefined) errs++;

    // Pre-sized sparse array (else branch: Idx < ArrayLength(O))
    const pre = new Array(FAR + 10);
    pre[FAR] = "far";
    if (pre.length !== FAR + 10 || pre[FAR] !== "far") errs++;
    pre.length = 10;
    if (pre.length !== 10 || pre[FAR] !== undefined) errs++;

    // Non-configurable far element in sloppy mode: stops at FAR + 1 without throwing
    const b = [];
    Object.defineProperty(b, FAR, pinnedDesc);
    b[FAR + 1] = "a";
    b[FAR + 2] = "b";
    b[FAR + 3] = "c";
    b[FAR + 4] = "d";
    if (b.length !== FAR + 5) errs++;
    b.length = 10;
    if (b.length !== FAR + 1 || b[FAR] !== "pinned" || b[FAR + 1] !== undefined || b[FAR + 4] !== undefined) errs++;

    // Non-configurable far element in strict mode: throws TypeError and stops at FAR + 1
    const c = [];
    Object.defineProperty(c, FAR, pinnedDesc);
    c[FAR + 1] = "a";
    c[FAR + 2] = "b";
    c[FAR + 3] = "c";
    c[FAR + 4] = "d";
    if (c.length !== FAR + 5) errs++;
    let threw = false;
    try {
      (function () { "use strict"; c.length = 10; })();
    } catch (e) {
      threw = e instanceof TypeError;
    }
    if (!threw || c.length !== FAR + 1 || c[FAR] !== "pinned" || c[FAR + 4] !== undefined) errs++;
  });
  report("overflow-growth-and-non-configurable", errs);
})();

if (bad > 0) {
  throw new Error("array-far-index-gc failed: " + bad + " part(s)");
}
console.log("ok");
