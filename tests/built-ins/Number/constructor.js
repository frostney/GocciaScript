describe("Number constructor", () => {
  test("new Number() creates wrapper object", () => {
    const n = new Number(42);
    expect(typeof n).toBe("object");
    expect(n.valueOf()).toBe(42);
  });

  test("new Number() has number methods", () => {
    const n = new Number(3.14159);
    expect(n.toFixed(2)).toBe("3.14");
  });

  test("Number wrapper prototypes are wired to the realm intrinsics", () => {
    expect(Object.getPrototypeOf(Number.prototype)).toBe(Object.prototype);
    expect(Object.getPrototypeOf(new Number(1))).toBe(Number.prototype);
  });

  test("boxed Number respects an explicit null prototype", () => {
    const boxed = Object(7);

    Object.setPrototypeOf(boxed, null);

    expect(Object.getPrototypeOf(boxed)).toBeNull();
    expect(boxed.valueOf).toBeUndefined();
    expect(boxed.toString).toBeUndefined();
  });

  test("newTarget fallback uses intrinsic Number.prototype, not mutable global Number", () => {
    const OriginalNumber = Number;
    const originalPrototype = Number.prototype;
    const fakePrototype = {};

    const NewTarget = Object.defineProperty((class Target {}).bind(null), "prototype", {
      value: null,
    });

    globalThis.Number = { prototype: fakePrototype };
    try {
      const boxed = Reflect.construct(OriginalNumber, [3], NewTarget);
      expect(Object.getPrototypeOf(boxed)).toBe(originalPrototype);
    } finally {
      globalThis.Number = OriginalNumber;
    }
  });

  test("Number() as function returns primitive", () => {
    const n = Number("42");
    expect(typeof n).toBe("number");
    expect(n).toBe(42);
  });

  test("Number() trims ECMAScript whitespace before parsing +Infinity", () => {
    expect(Number("\uFEFF+Infinity\u00A0")).toBe(Infinity);
    expect(+"\uFEFF+Infinity\u00A0").toBe(Infinity);
  });

  test("new Number() instanceof Number", () => {
    const n = new Number(42);
    expect(n instanceof Number).toBe(true);
  });

  test("Number(obj) invokes user valueOf() (ES2026 §7.1.4 ToNumber)", () => {
    class Foo {
      valueOf() { return 42; }
    }
    expect(Number(new Foo())).toBe(42);
  });

  test("Number(obj) prefers valueOf() over toString() (number hint)", () => {
    const obj = {
      valueOf() { return 7; },
      toString() { return "99"; },
    };
    expect(Number(obj)).toBe(7);
  });

  test("Number(obj) falls back to toString() when valueOf() returns non-primitive", () => {
    const obj = {
      valueOf() { return {}; },
      toString() { return "123"; },
    };
    expect(Number(obj)).toBe(123);
  });

  test("Number(obj) throws TypeError when neither method returns a primitive", () => {
    const obj = {
      valueOf() { return {}; },
      toString() { return {}; },
    };
    expect(() => Number(obj)).toThrow(TypeError);
  });

  test("new Number(obj) invokes user valueOf() and wraps the result", () => {
    class Foo {
      valueOf() { return 7; }
    }
    const n = new Number(new Foo());
    expect(typeof n).toBe("object");
    expect(n.valueOf()).toBe(7);
  });

  test("Number(numberWrapper) unwraps via valueOf()", () => {
    const wrapped = new Number(55);
    expect(Number(wrapped)).toBe(55);
  });

  test("Number(Symbol()) throws TypeError", () => {
    expect(() => Number(Symbol("x"))).toThrow(TypeError);
  });

  test("Number(BigInt) explicitly converts while implicit coercion throws", () => {
    expect(Number(42n)).toBe(42);
    expect(new Number(42n).valueOf()).toBe(42);
    expect(() => 42n * 1).toThrow(TypeError);
  });

  test("Number(BigInt) keeps the full 53-bit significand above 2^63", () => {
    // Exactly representable as Number: (2^53 - 1) * 2^11 uses all 53
    // significand bits, 1728 * 10^19 uses 49; rounding to 24 bits would
    // change both.
    expect(BigInt(Number(18446744073709549568n))).toBe(18446744073709549568n);
    expect(BigInt(Number(-18446744073709549568n))).toBe(-18446744073709549568n);
    expect(BigInt(Number(17280000000000000000000n))).toBe(17280000000000000000000n);
    expect(Number(18446744073709549568n)).toBe(18446744073709549568);
  });

  test("Number(array) coerces via ToPrimitive, not element-wise", () => {
    expect(Number([])).toBe(0);
    expect(Number([42])).toBe(42);
    expect(Number([1, 2])).toBeNaN();
    expect(Number([true])).toBeNaN();
    expect(Number([false])).toBeNaN();
    expect(Number([null])).toBe(0);
    expect(Number([undefined])).toBe(0);
  });

  test("rounds normal halfway cases decided past the 17th digit", () => {
    const evenNormal = "1.00000000000000011102230246251565404236316680908203125";
    expect(Number(evenNormal)).toBe(1);
    expect(Number(evenNormal + "0".repeat(1000))).toBe(1);
    expect(Number(evenNormal + "0".repeat(1000) + "1")).toBe(1 + Number.EPSILON);
    expect(Number("-" + evenNormal + "0".repeat(1000))).toBe(-1);
    expect(Number("-" + evenNormal + "0".repeat(1000) + "1")).toBe(-(1 + Number.EPSILON));

    const oddNormal = "1.00000000000000033306690738754696212708950042724609375";
    const oddNormalBelow = "1.00000000000000033306690738754696212708950042724609374";
    expect(Number(oddNormal)).toBe(1 + 2 * Number.EPSILON);
    expect(Number(oddNormal + "0".repeat(1000))).toBe(1 + 2 * Number.EPSILON);
    expect(Number(oddNormalBelow + "9".repeat(1000))).toBe(1 + Number.EPSILON);
  });

  test("preserves trailing zeros before a distant non-zero digit", () => {
    expect(Number("0.5" + "0".repeat(1000) + "1")).toBe(0.5);
    expect(Number("0.5" + "0".repeat(1000))).toBe(0.5);
  });

  test("rounds the smallest subnormal midpoint across fractional, exponent, and cross-dot forms", () => {
    const minMidDigits = (5n ** 1075n).toString();
    const minMid = minMidDigits[0] + "." + minMidDigits.slice(1);
    expect(Object.is(Number(minMid + "e-324"), 0)).toBe(true);
    expect(Object.is(Number(minMid + "0".repeat(1000) + "e-324"), 0)).toBe(true);
    expect(Number(minMid + "0".repeat(1000) + "1e-324")).toBe(Number.MIN_VALUE);
    expect(Object.is(Number(minMidDigits + "0".repeat(1000) + "e-2075"), 0)).toBe(true);
    expect(Number(minMidDigits + "0".repeat(1000) + "1e-2076")).toBe(Number.MIN_VALUE);
    expect(Object.is(Number(minMidDigits + "0".repeat(1000) + "." + "0".repeat(1000) + "e-2075"), 0)).toBe(true);
    expect(Number(minMidDigits + "0".repeat(1000) + "." + "0".repeat(1000) + "1e-2075")).toBe(Number.MIN_VALUE);
    expect(Object.is(Number("-" + minMid + "0".repeat(1000) + "e-324"), -0)).toBe(true);
    expect(Number("-" + minMid + "0".repeat(1000) + "1e-324")).toBe(-Number.MIN_VALUE);
  });

  test("rounds maximum-length 768-digit midpoints accurately", () => {
    const evenMaxMidDigits = (((1n << 54n) - 3n) * (5n ** 1075n)).toString();
    const evenMaxMid = evenMaxMidDigits[0] + "." + evenMaxMidDigits.slice(1);
    const evenLow = (2 ** 53 - 2) * 2 ** -1074;
    const evenHigh = (2 ** 53 - 1) * 2 ** -1074;
    expect(Number(evenMaxMid + "e-308")).toBe(evenLow);
    expect(Number(evenMaxMid + "0".repeat(1000) + "e-308")).toBe(evenLow);
    expect(Number(evenMaxMid + "0".repeat(1000) + "1e-308")).toBe(evenHigh);
    expect(Number(evenMaxMidDigits + "0".repeat(1000) + "." + "0".repeat(1000) + "e-2075")).toBe(evenLow);
    expect(Number(evenMaxMidDigits + "0".repeat(1000) + "." + "0".repeat(1000) + "1e-2075")).toBe(evenHigh);

    const oddMaxMidDigits = (((1n << 54n) - 1n) * (5n ** 1075n)).toString();
    const oddMaxMid = oddMaxMidDigits[0] + "." + oddMaxMidDigits.slice(1);
    const oddMaxMidBelowDigits = ((((1n << 54n) - 1n) * (5n ** 1075n)) - 1n).toString();
    const oddMaxMidBelow = oddMaxMidBelowDigits[0] + "." + oddMaxMidBelowDigits.slice(1);
    expect(Number(oddMaxMid + "e-308")).toBe(2 ** -1021);
    expect(Number(oddMaxMid + "0".repeat(1000) + "e-308")).toBe(2 ** -1021);
    expect(Number(oddMaxMidBelow + "9".repeat(1000) + "e-308")).toBe(evenHigh);
  });

  test("rounds the overflow midpoint around Number.MAX_VALUE", () => {
    const overflowMid = (((1n << 54n) - 1n) * (1n << 970n)).toString();
    const overflowBelow = ((((1n << 54n) - 1n) * (1n << 970n)) - 1n).toString();
    expect(Number(overflowMid)).toBe(Infinity);
    expect(Number(overflowMid + "." + "0".repeat(1000))).toBe(Infinity);
    expect(Number(overflowMid + "." + "0".repeat(1000) + "1")).toBe(Infinity);
    expect(Number(overflowBelow + "." + "9".repeat(1000))).toBe(Number.MAX_VALUE);
    expect(Number("-" + overflowMid + "." + "0".repeat(1000))).toBe(-Infinity);
    expect(Number("-" + overflowBelow + "." + "9".repeat(1000))).toBe(-Number.MAX_VALUE);
  });

  test("preserves decimal scale for long fractions and negative-exponent integers", () => {
    expect(Number("0." + "1".repeat(50000))).toBe(1 / 9);
    expect(Number("1".repeat(50000) + "e-50000")).toBe(1 / 9);
    expect(Number("1" + "0".repeat(50000) + "e-50000")).toBe(1);
    expect(Number("0." + "0".repeat(50000) + "1e50000")).toBe(0.1);
  });

  test("leading fraction zeros cancel an exponent past 1,000,000", () => {
    const zeros = "0".repeat(1000001);
    expect(Number("0." + zeros + "1e1000001")).toBe(0.1);
    expect(Number("0." + zeros + "1e1000002")).toBe(1);
    expect(Number("0." + zeros + "1e1000000")).toBe(0.01);
    expect(Number("-0." + zeros + "1e1000001")).toBe(-0.1);
    // Fewer than a million zeros are enough once they bring the exponent back into range.
    expect(Number("0." + "0".repeat(999800) + "1e1000100")).toBe(1e299);
  });

  test("trailing integer zeros cancel a negative exponent past 1,000,000", () => {
    const zeros = "0".repeat(1000001);
    expect(Number("1" + zeros + "e-1000001")).toBe(1);
    expect(Number("1" + zeros + "e-1000002")).toBe(0.1);
    expect(Number("1" + zeros + "e-1000000")).toBe(10);
    expect(Number("-1" + zeros + "e-1000001")).toBe(-1);
  });

  test("integer digits dropped past the 768th cancel a negative exponent past 1,000,000", () => {
    expect(Number("1".repeat(1000001) + "e-1000001")).toBe(1 / 9);
  });

  test("rounds the smallest subnormal midpoint reached through an exponent past 1,000,000", () => {
    const zeros = "0".repeat(1000500);
    const minMidDigits = (5n ** 1075n).toString();
    expect(Object.is(Number("0." + zeros + minMidDigits + "e1000177"), 0)).toBe(true);
    expect(Number("0." + zeros + minMidDigits + "0001e1000177")).toBe(Number.MIN_VALUE);
    expect(Object.is(Number("-0." + zeros + minMidDigits + "e1000177"), -0)).toBe(true);
    expect(Number("-0." + zeros + minMidDigits + "0001e1000177")).toBe(-Number.MIN_VALUE);
  });

  test("rounds the overflow midpoint reached through an exponent past 1,000,000", () => {
    const zeros = "0".repeat(1000500);
    const overflowMid = (((1n << 54n) - 1n) * (1n << 970n)).toString();
    const overflowBelow = ((((1n << 54n) - 1n) * (1n << 970n)) - 1n).toString();
    expect(Number("0." + zeros + overflowMid + "e1000809")).toBe(Infinity);
    expect(Number("0." + zeros + overflowBelow + "9999e1000809")).toBe(Number.MAX_VALUE);
    expect(Number(overflowMid + zeros + "e-1000500")).toBe(Infinity);
    expect(Number(overflowBelow + "9999" + zeros + "e-1000504")).toBe(Number.MAX_VALUE);
  });

  test("reads an exponent past 1,000,000 written with 5,000 leading zeros", () => {
    const zeros = "0".repeat(1000001);
    expect(Number("0." + zeros + "1e+" + "0".repeat(5000) + "1000001")).toBe(0.1);
    expect(Number("1" + zeros + "e-" + "0".repeat(5000) + "1000001")).toBe(1);
  });

  test("an exponent with no digits to cancel it gives Infinity or zero, with the sign kept", () => {
    expect(Number("1e100000000000000000000")).toBe(Infinity);
    expect(Number("-1e100000000000000000000")).toBe(-Infinity);
    expect(Object.is(Number("1e-100000000000000000000"), 0)).toBe(true);
    expect(Object.is(Number("-1e-100000000000000000000"), -0)).toBe(true);
  });

  test("an exponent too large for its digits to cancel gives Infinity or zero, with the sign kept", () => {
    const zeros = "0".repeat(1000001);
    expect(Number("0." + zeros + "1e1000000000000000")).toBe(Infinity);
    expect(Number("-0." + zeros + "1e1000000000000000")).toBe(-Infinity);
    expect(Object.is(Number("1" + zeros + "e-1000000000000000"), 0)).toBe(true);
    expect(Object.is(Number("-1" + zeros + "e-1000000000000000"), -0)).toBe(true);
    expect(Number("0." + zeros + "1e" + "9".repeat(5000))).toBe(Infinity);
    expect(Object.is(Number("-1" + zeros + "e-" + "9".repeat(5000)), -0)).toBe(true);
  });

  test("a zero significand keeps its sign under an exponent past 1,000,000", () => {
    expect(Object.is(Number("0e" + "9".repeat(5000)), 0)).toBe(true);
    expect(Object.is(Number("-0e" + "9".repeat(5000)), -0)).toBe(true);
  });

  test("converting a long decimal stays within 3x of linear growth", () => {
    // Pair the large and small inputs inside each round, alternating which runs
    // first, and take the median of the per-round ratios so load shifting between
    // stretches does not skew linear code past the bound.
    const MIN_ROUND_MS = 15;
    const MAX_LARGE_CALLS = 200;
    const ROUNDS = 11;
    const timeBatch = (text, calls) => {
      const start = performance.now();
      for (const _ of Array.from({ length: calls })) {
        Number(text);
      }
      return (performance.now() - start) / calls;
    };
    const growth = (smallText, largeText, scale) => {
      Number(smallText);
      const probeStart = performance.now();
      Number(largeText);
      const probe = Math.max(performance.now() - probeStart, 0.01);
      const largeCalls = Math.min(
        MAX_LARGE_CALLS,
        Math.max(1, Math.ceil(MIN_ROUND_MS / probe)),
      );
      const smallCalls = largeCalls * scale;
      const ratios = [];
      for (const round of Array.from({ length: ROUNDS }, (_, index) => index)) {
        let smallTime;
        let largeTime;
        if (round % 2 === 0) {
          largeTime = timeBatch(largeText, largeCalls);
          smallTime = timeBatch(smallText, smallCalls);
        } else {
          smallTime = timeBatch(smallText, smallCalls);
          largeTime = timeBatch(largeText, largeCalls);
        }
        ratios.push(largeTime / smallTime);
      }
      ratios.sort((a, b) => a - b);
      return ratios[Math.floor(ratios.length / 2)];
    };

    // 10x more digits costs about 10x as much when linear, ~100x when quadratic.
    const smallFraction = "0." + "1".repeat(5000);
    const largeFraction = "0." + "1".repeat(50000);
    expect(Number(smallFraction)).toBe(1 / 9);
    expect(Number(largeFraction)).toBe(1 / 9);
    expect(growth(smallFraction, largeFraction, 10)).toBeLessThan(30);

    const smallIntegerExp = "1".repeat(5000) + "e-5000";
    const largeIntegerExp = "1".repeat(50000) + "e-50000";
    expect(Number(smallIntegerExp)).toBe(1 / 9);
    expect(Number(largeIntegerExp)).toBe(1 / 9);
    expect(growth(smallIntegerExp, largeIntegerExp, 10)).toBeLessThan(30);
  });

  test("parses strings with long whitespace and long leading zeros in every base", () => {
    const ws = " ".repeat(20000);
    expect(Number(ws + "0".repeat(20000) + "1" + ws)).toBe(1);
    expect(+(ws + "0".repeat(20000) + "1" + ws)).toBe(1);
    expect(Number(ws + "0x" + "0".repeat(20000) + "ff" + ws)).toBe(255);
    expect(Number("0b" + "0".repeat(20000) + "101")).toBe(5);
    expect(Number("0o" + "0".repeat(20000) + "77")).toBe(63);
  });

  test("a hexadecimal string past the largest number is Infinity", () => {
    expect(Number("0x" + "1".repeat(300))).toBe(Infinity);
  });
});
