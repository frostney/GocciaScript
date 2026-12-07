// ToStringV compared the primitive returned by ToPrimitiveV against its unrooted V parameter: when a minor
// collection ran inside toString or Symbol.toPrimitive, the object moved out of the nursery and the fresh string
// could be allocated at the object's former nursery address, making P = V spuriously throw TypeError (#2777).
// Prints ok.

let bad = 0;
const failures = [];

function check(label, actual, expected) {
  if (actual !== expected) {
    bad++;
    if (failures.length < 5) failures.push(label + ": expected " + expected + ", got " + actual);
  }
}

// Part 1: deterministic alignment using GocciaHost.gc() (hits at 16, 64, 128 KB and default nursery).
if (typeof GocciaHost !== "undefined" && typeof GocciaHost.gc === "function") {
  function makeToString(padLen) {
    return function () {
      GocciaHost.gc();
      if (padLen > 0) "p".repeat(padLen);
      return "s".repeat(2);
    };
  }
  function makeToPrimitive(padLen) {
    return function (hint) {
      GocciaHost.gc();
      if (padLen > 0) "p".repeat(padLen);
      return hint === "string" ? "s".repeat(2) : "d".repeat(2);
    };
  }
  for (let pad = 0; pad < 16; pad++) {
    const fn = makeToString(pad);
    const primFn = makeToPrimitive(pad);

    GocciaHost.gc();
    const o1 = { toString: fn };
    try {
      check("String(o1)", String(o1), "ss");
    } catch (e) {
      bad++;
      if (failures.length < 5) failures.push("String(o1) pad=" + pad + ": " + e.name + ": " + e.message);
    }

    GocciaHost.gc();
    const o2 = { toString: fn };
    try {
      check("template", `${o2}`, "ss");
    } catch (e) {
      bad++;
      if (failures.length < 5) failures.push("template pad=" + pad + ": " + e.name + ": " + e.message);
    }

    GocciaHost.gc();
    const o3 = { toString: fn };
    try {
      check("join", [o3].join(), "ss");
    } catch (e) {
      bad++;
      if (failures.length < 5) failures.push("join pad=" + pad + ": " + e.name + ": " + e.message);
    }

    GocciaHost.gc();
    const o4 = { [Symbol.toPrimitive]: primFn };
    try {
      check("toPrimitive", String(o4), "ss");
    } catch (e) {
      bad++;
      if (failures.length < 5) failures.push("toPrimitive pad=" + pad + ": " + e.name + ": " + e.message);
    }
  }
}

// Part 2: organic minor-collection wrap-around without GocciaHost.gc() (hits at 16 KB nursery).
const churn = (n) => {
  let a = null;
  for (let i = 0; i < n; i++) a = { i };
  return a;
};
for (let k = 0; k < 12; k++) {
  for (let q = 0; q < 220; q++) {
    const pad = "a".repeat(4 * k);
    const obj = {
      toString() {
        churn(q + 1);
        return "s".repeat(2);
      },
    };
    try {
      check("organic", String(obj), "ss");
    } catch (e) {
      bad++;
      if (failures.length < 5) failures.push("organic k=" + k + " q=" + q + ": " + e.name + ": " + e.message);
    }
  }
}

console.log(bad === 0 ? "ok" : "FAILED " + bad + ": " + failures.join(" | "));
