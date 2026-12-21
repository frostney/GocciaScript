describe('Array.prototype.concat', () => {
  test('concatenates two arrays', () => {
    const result = [1, 2].concat([3, 4]);
    expect(result.length).toBe(4);
    expect(result[0]).toBe(1);
    expect(result[3]).toBe(4);
  });

  test('concatenates multiple arrays', () => {
    const result = [1].concat([2], [3], [4]);
    expect(result.length).toBe(4);
  });

  test('adds non-array values directly', () => {
    const result = [1, 2].concat(3, 4);
    expect(result.length).toBe(4);
    expect(result[2]).toBe(3);
  });

  test('does not modify original arrays', () => {
    const arr1 = [1, 2];
    const arr2 = [3, 4];
    const result = arr1.concat(arr2);
    expect(arr1.length).toBe(2);
    expect(arr2.length).toBe(2);
    expect(result.length).toBe(4);
  });

  test('concat with no arguments returns shallow copy', () => {
    const arr = [1, 2, 3];
    const result = arr.concat();
    expect(result).toEqual([1, 2, 3]);
    expect(result).not.toBe(arr);
  });

  test('concat with empty arrays', () => {
    expect([1, 2].concat([])).toEqual([1, 2]);
    expect([].concat([1, 2])).toEqual([1, 2]);
    expect([].concat([])).toEqual([]);
  });

  test('concat with mixed arrays and non-arrays', () => {
    const result = [1].concat([2, 3], 4, [5]);
    expect(result).toEqual([1, 2, 3, 4, 5]);
  });

  test('concat with null and undefined values', () => {
    const result = [1].concat(null, undefined);
    expect(result).toEqual([1, null, undefined]);
  });

  test('concat with nested arrays does not flatten', () => {
    const result = [1].concat([[2, 3]]);
    expect(result.length).toBe(2);
    expect(result[0]).toBe(1);
    expect(result[1]).toEqual([2, 3]);
  });

  test('does not spread non-array receiver (IsConcatSpreadable)', () => {
    const arrayLike = { 0: 'a', 1: 'b', 2: 'c', length: 3 };
    const result = Array.prototype.concat.call(arrayLike, ['d']);
    expect(result.length).toBe(2);
    expect(result[0]).toBe(arrayLike);
    expect(result[1]).toBe('d');
  });

  test('spreads receiver with Symbol.isConcatSpreadable', () => {
    const obj = { 0: 'a', 1: 'b', length: 2, [Symbol.isConcatSpreadable]: true };
    const result = Array.prototype.concat.call(obj, ['c']);
    expect(result).toEqual(['a', 'b', 'c']);
  });

  test('preserves holes from sparse array', () => {
    const result = [1, ,].concat([2]);
    expect(result.length).toBe(3);
    expect(0 in result).toBe(true);
    expect(1 in result).toBe(false);
    expect(result[2]).toBe(2);
  });

  test('throws TypeError when spreading a value would push n past Number.MAX_SAFE_INTEGER', () => {
    const spreadable = {
      length: Number.MAX_SAFE_INTEGER,
      [Symbol.isConcatSpreadable]: true,
    };
    expect(() => [1].concat(spreadable)).toThrow(TypeError);
  });
});

describe.runIf(typeof Goccia !== "undefined")("concat across a collection", () => {
  test('spreads array when Symbol.isConcatSpreadable getter triggers GC and returns undefined', () => {
    for (const round of Array.from({ length: 10 }, (_, k) => k)) {
      const item = [round, round + 1];
      Object.defineProperty(item, Symbol.isConcatSpreadable, {
        configurable: true,
        get() {
          Goccia.gc();
          return undefined;
        },
      });
      expect([].concat(item)).toEqual([round, round + 1]);
    }
  });

  // Sees the defect through one allocation layout only, so check it again when the size of an
  // array record changes. A build with the defect ends the test runner with an access violation,
  // not a failed assertion, once a new array lands exactly at the nursery address the argument's
  // stale copy points to. The test assumes that a 5-element array is one 8-byte slot larger than
  // a 4-element one (120 and 112 bytes today: a minimum capacity of four slots at most) and that
  // a 4-element array is at most 24 slots long. Each padding array then moves the argument 8
  // bytes against the stride of the getter's arrays, and one round in 14 lines the two up. With
  // padding and getter arrays of the same size the test passes on a build with the defect, and
  // so can other pairs of sizes (5 and 8 elements do today) or a stride past 192 bytes.
  test('spreads array-like when length getter triggers GC and allocates arrays', () => {
    const rounds = Array.from({ length: 24 }, (_, k) => k);
    const padLists = rounds.map((n) => rounds.slice(0, n));
    const churnIndices = Array.from({ length: 48 }, (_, k) => k);
    let sink = null;
    for (const round of rounds) {
      Goccia.gc();
      for (const p of padLists[round]) {
        sink = [p, 1, 2, 3, 4];
      }
      const arrayLike = {
        0: 'v' + round,
        [Symbol.isConcatSpreadable]: true,
        get length() {
          Goccia.gc();
          for (const i of churnIndices) {
            sink = [i, i + 1, i + 2, i + 3];
          }
          return 1;
        },
      };
      expect([].concat(arrayLike)).toEqual(['v' + round]);
    }
  });
});
