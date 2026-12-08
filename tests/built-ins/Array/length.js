/*---
description: Reading and setting the length of an Array instance
features: [Array]
---*/

const lengthOf = (array) => array.length;

test("length follows elements added and removed", () => {
  const array = [];
  const seen = [];
  for (const value of [1, 2, 3]) {
    array.push(value);
    seen.push(array.length);
  }
  array.pop();
  seen.push(lengthOf(array));
  array.length = 0;
  seen.push(lengthOf(array));
  expect(seen).toEqual([1, 2, 3, 2, 0]);
});

test("length counts holes and a length set past the elements", () => {
  const holey = [1, , 3];
  expect(lengthOf(holey)).toBe(3);
  const grown = [1];
  grown.length = 5;
  expect(lengthOf(grown)).toBe(5);
  expect(grown[4]).toBe(undefined);
  const far = [];
  far[9] = "x";
  expect(lengthOf(far)).toBe(10);
  expect(lengthOf(new Array(7))).toBe(7);
});

test("length read through an object property matches the array", () => {
  const holder = { items: [4, 5, 6] };
  const total = () => {
    let sum = 0;
    for (const index of [0, 1, 2, 3]) {
      if (index < holder.items.length) {
        sum += holder.items[index];
      }
    }
    return sum;
  };
  expect(total()).toBe(15);
  holder.items.push(7);
  expect(total()).toBe(22);
});

test("a frozen array and a non-writable length still report the length", () => {
  const frozen = Object.freeze([1, 2]);
  expect(lengthOf(frozen)).toBe(2);
  const fixed = [1, 2, 3];
  Object.defineProperty(fixed, "length", { writable: false });
  expect(lengthOf(fixed)).toBe(3);
  expect(() => fixed.push(4)).toThrow(TypeError);
  expect(lengthOf(fixed)).toBe(3);
});

test("a subclass instance and a proxy report the length", () => {
  class Stack extends Array {}
  const stack = new Stack();
  stack.push(1, 2);
  expect(lengthOf(stack)).toBe(2);

  let reads = 0;
  const proxy = new Proxy([1, 2, 3], {
    get(target, key, receiver) {
      if (key === "length") {
        reads++;
        return 42;
      }
      return Reflect.get(target, key, receiver);
    },
  });
  expect(lengthOf(proxy)).toBe(42);
  expect(reads).toBe(1);
});

test("a length on the prototype chain does not shadow an array's own length", () => {
  const array = [1, 2, 3];
  Object.setPrototypeOf(array, {
    get length() {
      return 99;
    },
  });
  expect(lengthOf(array)).toBe(3);
});

test("defining length keeps calling the original valueOf after a collection and fresh allocation", () => {
  const array = [1, 2, 3, 4, 5];
  let originalCalls = 0;
  let otherCalls = 0;
  let other = null;
  Goccia.gc();
  const value = {
    valueOf() {
      originalCalls++;
      Goccia.gc();
      other = {
        valueOf() {
          otherCalls++;
          return 3;
        },
      };
      return 3;
    },
  };
  Object.defineProperty(array, "length", { value });
  expect(array.length).toBe(3);
  expect(originalCalls).toBe(2);
  expect(otherCalls).toBe(0);
  expect(other !== null).toBe(true);
});

const lengthPair = (first, second) => {
  let calls = 0;
  return {
    get calls() {
      return calls;
    },
    valueOf() {
      return calls++ === 0 ? first : second;
    },
  };
};

test("assigning length throws RangeError when first conversion is below second", () => {
  const array = [1, 2, 3];
  const value = lengthPair(1, 2);
  expect(() => {
    array.length = value;
  }).toThrow(RangeError);
  expect(array.length).toBe(3);
  expect(value.calls).toBe(2);
});

test("assigning length throws RangeError when first conversion is above second", () => {
  const array = [1, 2, 3];
  const value = lengthPair(3, 1);
  expect(() => {
    array.length = value;
  }).toThrow(RangeError);
  expect(array.length).toBe(3);
  expect(value.calls).toBe(2);
});

test("assigning length throws RangeError when first is fractional and does not match second", () => {
  const array = [1, 2, 3];
  const value = lengthPair(1.5, 2);
  expect(() => {
    array.length = value;
  }).toThrow(RangeError);
  expect(array.length).toBe(3);
  expect(value.calls).toBe(2);
});

test("assigning length throws RangeError when first is negative and second does not match wrapped uint32", () => {
  const array = [1, 2];
  const value = lengthPair(-1, 0);
  expect(() => {
    array.length = value;
  }).toThrow(RangeError);
  expect(array.length).toBe(2);
  expect(value.calls).toBe(2);
});

test("assigning length throws RangeError when first is NaN and second is nonzero", () => {
  const array = [1, 2];
  const value = lengthPair(NaN, 1);
  expect(() => {
    array.length = value;
  }).toThrow(RangeError);
  expect(array.length).toBe(2);
  expect(value.calls).toBe(2);
});

test("assigning length throws RangeError when first is Infinity and second is nonzero", () => {
  const array = [1, 2];
  const value = lengthPair(Infinity, 1);
  expect(() => {
    array.length = value;
  }).toThrow(RangeError);
  expect(array.length).toBe(2);
  expect(value.calls).toBe(2);
});

test("assigning length throws RangeError when first is -Infinity and second is nonzero", () => {
  const array = [1, 2, 3];
  const value = lengthPair(-Infinity, 2);
  expect(() => {
    array.length = value;
  }).toThrow(RangeError);
  expect(array.length).toBe(3);
  expect(value.calls).toBe(2);
});

test("assigning length throws RangeError when first is -0 and second is nonzero", () => {
  const array = [1, 2];
  const value = lengthPair(-0, 1);
  expect(() => {
    array.length = value;
  }).toThrow(RangeError);
  expect(array.length).toBe(2);
  expect(value.calls).toBe(2);
});

test("assigning length throws RangeError when first is 2**32 and second is nonzero", () => {
  const array = [1, 2];
  const value = lengthPair(2 ** 32, 1);
  expect(() => {
    array.length = value;
  }).toThrow(RangeError);
  expect(array.length).toBe(2);
  expect(value.calls).toBe(2);
});

test("assigning length throws RangeError when first is past 2**32 and second does not match wrapped value", () => {
  const array = [1, 2, 3];
  const value = lengthPair(2 ** 32 + 1, 2);
  expect(() => {
    array.length = value;
  }).toThrow(RangeError);
  expect(array.length).toBe(3);
  expect(value.calls).toBe(2);
});

test("assigning length throws RangeError when first is nonzero and second is -0", () => {
  const array = [1, 2];
  const value = lengthPair(1, -0);
  expect(() => {
    array.length = value;
  }).toThrow(RangeError);
  expect(array.length).toBe(2);
  expect(value.calls).toBe(2);
});

test("assigning length via Object.assign throws RangeError when conversions disagree", () => {
  const array = [1, 2, 3];
  const value = lengthPair(1, 2);
  expect(() => {
    Object.assign(array, { length: value });
  }).toThrow(RangeError);
  expect(array.length).toBe(3);
  expect(value.calls).toBe(2);
});

test("assigning length via Object.assign throws RangeError for -1", () => {
  const array = [1, 2];
  expect(() => {
    Object.assign(array, { length: -1 });
  }).toThrow(RangeError);
  expect(array.length).toBe(2);
});

test("assigning length via Object.assign throws RangeError for -1 then 0", () => {
  const array = [1, 2];
  const value = lengthPair(-1, 0);
  expect(() => {
    Object.assign(array, { length: value });
  }).toThrow(RangeError);
  expect(array.length).toBe(2);
  expect(value.calls).toBe(2);
});

test("assigning length via Object.assign accepts 1.5 then 1", () => {
  const array = [1, 2, 3];
  const value = lengthPair(1.5, 1);
  Object.assign(array, { length: value });
  expect(array.length).toBe(1);
  expect(value.calls).toBe(2);
});

test("assigning length on an Array subclass throws RangeError when conversions disagree", () => {
  class SubArray extends Array {}
  const sub = new SubArray(1, 2, 3);
  const value = lengthPair(1, 2);
  expect(() => {
    sub.length = value;
  }).toThrow(RangeError);
  expect(sub.length).toBe(3);
  expect(value.calls).toBe(2);
});

test("assigning length through a no-trap Proxy accepts fractional first conversion matching second", () => {
  const array = [1, 2, 3];
  const proxy = new Proxy(array, {});
  const value = lengthPair(1.5, 1);
  proxy.length = value;
  expect(array.length).toBe(1);
  expect(value.calls).toBe(2);
});

test("assigning length invokes Symbol.toPrimitive twice and throws RangeError when results disagree", () => {
  const array = [1, 2, 3];
  const hints = [];
  const value = {
    [Symbol.toPrimitive](hint) {
      hints.push(hint);
      return hints.length;
    },
  };
  expect(() => {
    array.length = value;
  }).toThrow(RangeError);
  expect(hints).toEqual(["number", "number"]);
  expect(array.length).toBe(3);
});

test("assigning length invokes toString twice when valueOf returns an object and rejects mismatch", () => {
  const array = [1, 2, 3];
  let calls = 0;
  const value = {
    valueOf() {
      return {};
    },
    toString() {
      return String(++calls);
    },
  };
  expect(() => {
    array.length = value;
  }).toThrow(RangeError);
  expect(calls).toBe(2);
  expect(array.length).toBe(3);
});

test("assigning length accepts fractional first conversion when ToUint32 matches second", () => {
  const array = [1, 2, 3];
  const value = lengthPair(1.5, 1);
  array.length = value;
  expect(array.length).toBe(1);
  expect(value.calls).toBe(2);
});

test("assigning length accepts first past 2**32 when wrapped value matches second", () => {
  const array = [1, 2, 3];
  const value = lengthPair(2 ** 32 + 1, 1);
  array.length = value;
  expect(array.length).toBe(1);
  expect(value.calls).toBe(2);
});

test("assigning length accepts -1 then 2**32 - 1", () => {
  const array = [];
  const value = lengthPair(-1, 2 ** 32 - 1);
  array.length = value;
  expect(array.length).toBe(2 ** 32 - 1);
  expect(value.calls).toBe(2);
});

test("assigning length accepts -0 then 0", () => {
  const array = [1, 2];
  const value = lengthPair(-0, 0);
  array.length = value;
  expect(array.length).toBe(0);
  expect(value.calls).toBe(2);
});

test("assigning length accepts 0 then -0", () => {
  const array = [1, 2];
  const value = lengthPair(0, -0);
  array.length = value;
  expect(array.length).toBe(0);
  expect(value.calls).toBe(2);
});

test("assigning length accepts NaN then 0", () => {
  const array = [1];
  const value = lengthPair(NaN, 0);
  array.length = value;
  expect(array.length).toBe(0);
  expect(value.calls).toBe(2);
});

test("assigning length accepts Infinity then 0", () => {
  const array = [1];
  const value = lengthPair(Infinity, 0);
  array.length = value;
  expect(array.length).toBe(0);
  expect(value.calls).toBe(2);
});

test("assigning length accepts -Infinity then 0", () => {
  const array = [1];
  const value = lengthPair(-Infinity, 0);
  array.length = value;
  expect(array.length).toBe(0);
  expect(value.calls).toBe(2);
});

test("assigning length throws RangeError when second conversion is fractional", () => {
  const array = [1, 2];
  const value = lengthPair(1, 1.5);
  expect(() => {
    array.length = value;
  }).toThrow(RangeError);
  expect(array.length).toBe(2);
  expect(value.calls).toBe(2);
});

test("assigning length throws RangeError when second conversion is negative", () => {
  const array = [1, 2];
  const value = lengthPair(0, -1);
  expect(() => {
    array.length = value;
  }).toThrow(RangeError);
  expect(array.length).toBe(2);
  expect(value.calls).toBe(2);
});

test("assigning length throws RangeError when second conversion is NaN", () => {
  const array = [1, 2];
  const value = lengthPair(0, NaN);
  expect(() => {
    array.length = value;
  }).toThrow(RangeError);
  expect(array.length).toBe(2);
  expect(value.calls).toBe(2);
});

test("assigning length throws RangeError when second conversion is infinite", () => {
  const array = [1, 2];
  const value = lengthPair(0, Infinity);
  expect(() => {
    array.length = value;
  }).toThrow(RangeError);
  expect(array.length).toBe(2);
  expect(value.calls).toBe(2);
});

test("assigning length throws RangeError when second conversion is 2**32", () => {
  const array = [1, 2];
  const value = lengthPair(0, 2 ** 32);
  expect(() => {
    array.length = value;
  }).toThrow(RangeError);
  expect(array.length).toBe(2);
  expect(value.calls).toBe(2);
});

test("assigning length throws RangeError when second conversion is past 2**32", () => {
  const array = [1, 2];
  const value = lengthPair(1, 2 ** 32 + 1);
  expect(() => {
    array.length = value;
  }).toThrow(RangeError);
  expect(array.length).toBe(2);
  expect(value.calls).toBe(2);
});

test("assigning length surfaces a throwing first conversion without running the second", () => {
  const array = [1, 2];
  const sentinel = new Error("boom");
  let calls = 0;
  let caught = null;
  try {
    array.length = {
      valueOf() {
        calls++;
        throw sentinel;
      },
    };
  } catch (e) {
    caught = e;
  }
  expect(caught).toBe(sentinel);
  expect(calls).toBe(1);
  expect(array.length).toBe(2);
});

test("assigning length on a read-only length throws TypeError without calling valueOf", () => {
  const array = [1, 2];
  Object.defineProperty(array, "length", { writable: false });
  const value = lengthPair(1, 2);
  expect(() => {
    array.length = value;
  }).toThrow(TypeError);
  expect(value.calls).toBe(0);
  expect(array.length).toBe(2);
});

test("assigning length stops at a non-configurable element after both conversions", () => {
  const array = [10, 20, 30];
  Object.defineProperty(array, "1", { value: 20, configurable: false });
  const value = lengthPair(0.5, 0);
  expect(() => {
    array.length = value;
  }).toThrow(TypeError);
  expect(value.calls).toBe(2);
  expect(array.length).toBe(2);
  expect(array[2]).toBeUndefined();
});
