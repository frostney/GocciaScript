describe('Array.prototype.indexOf', () => {
  test('returns the index of the first matching element', () => {
    expect([1, 2, 3, 4, 5].indexOf(3)).toBe(2);
  });

  test('returns -1 if element not found', () => {
    expect([1, 2, 3].indexOf(10)).toBe(-1);
  });

  test('searches from fromIndex', () => {
    expect([1, 2, 3, 2, 1].indexOf(2, 2)).toBe(3);
  });

  test('uses strict equality', () => {
    expect([1, 2, 3].indexOf('2')).toBe(-1);
  });

  test('returns first occurrence index', () => {
    expect([1, 2, 3, 2, 1].indexOf(2)).toBe(1);
  });

  test('negative fromIndex counts from end', () => {
    const arr = [1, 2, 3, 4, 5];
    expect(arr.indexOf(3, -3)).toBe(2);
    expect(arr.indexOf(1, -2)).toBe(-1);
  });

  test('negative fromIndex beyond length searches from 0', () => {
    expect([1, 2, 3].indexOf(1, -100)).toBe(0);
  });

  test('NaN is not found by indexOf (uses strict equality)', () => {
    expect([NaN, 1, 2].indexOf(NaN)).toBe(-1);
  });

  test('distinguishes null and undefined', () => {
    expect([null, undefined].indexOf(null)).toBe(0);
    expect([null, undefined].indexOf(undefined)).toBe(1);
  });

  test('fromIndex at or beyond length returns -1', () => {
    expect([1, 2, 3].indexOf(1, 3)).toBe(-1);
    expect([1, 2, 3].indexOf(1, 100)).toBe(-1);
  });

  test('empty array returns -1', () => {
    expect([].indexOf(undefined)).toBe(-1);
  });

  test('generic receiver finds element in array-like', () => {
    const arrayLike = { 0: 'a', 1: 'b', 2: 'c', length: 3 };
    expect(Array.prototype.indexOf.call(arrayLike, 'b')).toBe(1);
    expect(Array.prototype.indexOf.call(arrayLike, 'z')).toBe(-1);
  });

  test('primitive this returns -1', () => {
    expect(Array.prototype.indexOf.call(true, 1)).toBe(-1);
    expect(Array.prototype.indexOf.call(42, 4)).toBe(-1);
  });

  test('null or undefined this throws TypeError', () => {
    expect(() => Array.prototype.indexOf.call(null, 1)).toThrow(TypeError);
    expect(() => Array.prototype.indexOf.call(undefined, 1)).toThrow(TypeError);
  });
});

describe.runIf(typeof Goccia !== "undefined")("indexOf across a collection", () => {
  test('finds runtime-created string after prototype getter triggers GC and restores Array.prototype', () => {
    for (const round of Array.from({ length: 10 }, (_, k) => k)) {
      const arr = [, 's' + round, 2];
      const proto = Object.create(Array.prototype, {
        0: {
          configurable: true,
          get() {
            Goccia.gc();
            Object.setPrototypeOf(arr, Array.prototype);
            return 0;
          },
        },
      });
      Object.setPrototypeOf(arr, proto);
      expect(arr.indexOf('s' + round)).toBe(1);
    }
  });

  test('finds runtime-created BigInt after prototype getter triggers GC and restores Array.prototype', () => {
    for (const round of Array.from({ length: 10 }, (_, k) => k)) {
      const arr = [, BigInt(round) + 100000000000000000000n, 2];
      const proto = Object.create(Array.prototype, {
        0: {
          configurable: true,
          get() {
            Goccia.gc();
            Object.setPrototypeOf(arr, Array.prototype);
            return 0;
          },
        },
      });
      Object.setPrototypeOf(arr, proto);
      expect(arr.indexOf(BigInt(round) + 100000000000000000000n)).toBe(1);
    }
  });

  test('finds newly allocated object after prototype getter triggers GC and restores Array.prototype', () => {
    for (const round of Array.from({ length: 10 }, (_, k) => k)) {
      const target = { round };
      const arr = [, target, 2];
      const proto = Object.create(Array.prototype, {
        0: {
          configurable: true,
          get() {
            Goccia.gc();
            Object.setPrototypeOf(arr, Array.prototype);
            return 0;
          },
        },
      });
      Object.setPrototypeOf(arr, proto);
      expect(arr.indexOf(target)).toBe(1);
    }
  });
});
