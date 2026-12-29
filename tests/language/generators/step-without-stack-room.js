/*---
description: >
  A loop or array pattern whose generator has no stack left to run in throws
  a RangeError and does not call the generator's return(): a next() that
  throws leaves the iterator done.
features: [generators, for-of, destructuring-binding]
---*/

const makers = {
  // more variables than the recursion below has, so that the generator's step is what finds no room
  *wide() {
    let r0 = 0, r1 = 1, r2 = 2, r3 = 3, r4 = 4, r5 = 5, r6 = 6, r7 = 7, r8 = 8, r9 = 9, r10 = 10, r11 = 11, r12 =
      12, r13 = 13, r14 = 14, r15 = 15, r16 = 16, r17 = 17, r18 = 18, r19 = 19, r20 = 20, r21 = 21, r22 = 22, r23
      = 23, r24 = 24, r25 = 25, r26 = 26, r27 = 27, r28 = 28, r29 = 29, r30 = 30, r31 = 31, r32 = 32, r33 = 33,
      r34 = 34, r35 = 35, r36 = 36, r37 = 37, r38 = 38, r39 = 39, r40 = 40, r41 = 41, r42 = 42, r43 = 43, r44 =
      44, r45 = 45, r46 = 46, r47 = 47, r48 = 48, r49 = 49, r50 = 50, r51 = 51, r52 = 52, r53 = 53, r54 = 54, r55
      = 55, r56 = 56, r57 = 57, r58 = 58, r59 = 59, r60 = 60, r61 = 61, r62 = 62, r63 = 63, r64 = 64, r65 = 65,
      r66 = 66, r67 = 67, r68 = 68, r69 = 69, r70 = 70, r71 = 71, r72 = 72, r73 = 73, r74 = 74, r75 = 75, r76 =
      76, r77 = 77, r78 = 78, r79 = 79, r80 = 80, r81 = 81, r82 = 82, r83 = 83, r84 = 84, r85 = 85, r86 = 86, r87
      = 87, r88 = 88, r89 = 89, r90 = 90, r91 = 91, r92 = 92, r93 = 93, r94 = 94, r95 = 95, r96 = 96, r97 = 97,
      r98 = 98, r99 = 99;
    yield 1;
    yield 2;
    yield r0 + r99;
  },
};

// step(generator) at every depth, until one throws: its error, and the calls of return() while it threw
const probe = (step) => {
  let closes = 0;
  let failure = null;
  const close = (value) => { closes++; return { value, done: true }; };
  const start = () => {
    const generator = makers.wide();
    generator.next();
    generator.return = close;
    return generator;
  };
  const deep = (generator) => {
    let z0 = 0, z1 = 1, z2 = 2, z3 = 3, z4 = 4, z5 = 5, z6 = 6, z7 = 7, z8 = 8, z9 = 9, z10 = 10, z11 = 11, z12 =
      12, z13 = 13, z14 = 14, z15 = 15, z16 = 16, z17 = 17, z18 = 18, z19 = 19, z20 = 20, z21 = 21, z22 = 22, z23
      = 23, z24 = 24, z25 = 25, z26 = 26, z27 = 27, z28 = 28, z29 = 29, z30 = 30, z31 = 31, z32 = 32, z33 = 33,
      z34 = 34, z35 = 35, z36 = 36, z37 = 37, z38 = 38, z39 = 39, z40 = 40, z41 = 41, z42 = 42, z43 = 43, z44 =
      44, z45 = 45, z46 = 46, z47 = 47, z48 = 48, z49 = 49, z50 = 50, z51 = 51, z52 = 52, z53 = 53, z54 = 54, z55
      = 55, z56 = 56, z57 = 57, z58 = 58, z59 = 59;
    const before = closes;
    try { step(generator); } catch (error) { failure ??= { error, closes: closes - before }; throw error; }
    generator = null;   // or each call keeps its own, and memory runs out before the stack does
    // started here, where there is still room, and stepped one call deeper
    deep(start());
    return z0 + z59;
  };
  try { deep(start()); } catch (error) { if (failure === null) throw error; }
  return [failure.error instanceof RangeError, failure.closes];
};

// a collection at every allocation, with a stack this deep, takes minutes
const deepRuns = typeof Goccia === "undefined" || !Goccia.build.gcStress;

test.runIf(deepRuns)("for...of does not close it", () => {
  expect(probe((generator) => { for (const value of generator) { if (value === 0) break; } })).toEqual([true, 0]);
});

test.runIf(deepRuns)("an array pattern does not close it", () => {
  expect(probe((generator) => { const [first] = generator; return first; })).toEqual([true, 0]);
});

test.runIf(deepRuns)("spread does not close it", () => {
  expect(probe((generator) => [...generator])).toEqual([true, 0]);
});
