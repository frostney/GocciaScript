/*---
description: >
  Warning mode strips a statement's label and reads the statement as
  --compat-label reads it. A `break` or `continue` that names the stripped
  label is the jump without its label where that leaves the same statement:
  the innermost loop around it, or for `break` the innermost loop or switch.
  A jump inside a statement that warning mode skips does not run.
features: [parser-warnings, unsupported-features]
---*/

const hasGoccia = typeof Goccia !== "undefined";

describe.runIf(hasGoccia)("a jump whose label warning mode stripped", () => {
  test("break and continue to the innermost loop", () => {
    const seen = [];
    L: for (const x of [1, 2, 3, 4]) {
      if (x === 2) continue L;
      seen.push(x);
      if (x === 3) break L;
    }
    expect(seen).toEqual([1, 3]);
  });

  test("continue to the loop around a switch", () => {
    const seen = [];
    L: for (const x of [1, 2, 3]) {
      switch (x) {
        case 2:
          continue L;
        default:
          seen.push(x);
      }
    }
    expect(seen).toEqual([1, 3]);
  });

  test("break to a switch", () => {
    const seen = [];
    S: switch (1) {
      case 1:
        seen.push(1);
        break S;
      case 2:
        seen.push(2);
    }
    expect(seen).toEqual([1]);
  });

  test("a jump to either of two labels of one loop", () => {
    const seen = [];
    A: B: for (const x of [1, 2, 3]) {
      if (x === 1) continue A;
      seen.push(x);
      if (x === 2) break B;
    }
    expect(seen).toEqual([2]);
  });

  test("labels that are contextual keywords", () => {
    const seen = [];
    async: for (const x of [1, 2]) { seen.push(x); break async; }
    of: for (const x of [3, 4]) { if (x === 3) continue of; seen.push(x); }
    expect(seen).toEqual([1, 4]);
  });

  test("an unbraced loop body", () => {
    const seen = [];
    L: for (const x of [1, 2, 3]) if (x === 2) continue L; else seen.push(x);
    expect(seen).toEqual([1, 3]);
  });

  test("a jump through a try statement runs its finally block", () => {
    const seen = [];
    L: for (const x of [1, 2]) {
      try {
        seen.push(x);
        break L;
      } finally {
        seen.push("finally");
      }
    }
    expect(seen).toEqual([1, "finally"]);
  });

  test("a jump inside a skipped loop does not run", () => {
    const seen = [];
    L: for (const x of [1, 2]) {
      while (x > 0) { break L; }
      do { continue L; } while (false);
      seen.push(x);
    }
    expect(seen).toEqual([1, 2]);
  });

  test("a labelled loop after one with the same label", () => {
    const seen = [];
    L: for (const x of [1]) { seen.push(x); }
    L: for (const y of [2, 3]) { seen.push(y); break L; }
    expect(seen).toEqual([1, 2]);
  });
});
