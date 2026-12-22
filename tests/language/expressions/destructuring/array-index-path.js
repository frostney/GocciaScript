/*---
description: |
  An array binding pattern of a few plain names reads a plain array's first
  elements by index only when the iterator protocol would read the same
  values; a hole, a changed @@iterator or next, a subclass and an index
  getter give what the iterator protocol gives.
  ES2026 §8.6.3 IteratorBindingInitialization, §23.1.5.1 %ArrayIteratorPrototype%.next.
features: [destructuring, iterators, generators]
---*/

const pick3 = (src) => {
  const [a, b, c] = src;
  return [a, b, c];
};

test("a plain array, a short one and an empty one", () => {
  expect(pick3([1, 2, 3, 4])).toEqual([1, 2, 3]);
  expect(pick3([1])).toEqual([1, undefined, undefined]);
  expect(pick3([])).toEqual([undefined, undefined, undefined]);
});

test("a hole reads through Array.prototype", () => {
  Array.prototype[1] = "proto";
  try {
    expect(pick3([1, , 3])).toEqual([1, "proto", 3]);
  } finally {
    delete Array.prototype[1];
  }
  expect(pick3([1, , 3])).toEqual([1, undefined, 3]);
});

test("an index getter runs once per element read", () => {
  const src = [1, 2, 3];
  let reads = 0;
  Object.defineProperty(src, 1, {
    get() {
      reads++;
      return "got";
    },
  });
  expect(pick3(src)).toEqual([1, "got", 3]);
  expect(reads).toBe(1);
});

test("a changed Array.prototype[Symbol.iterator] is used", () => {
  const saved = Array.prototype[Symbol.iterator];
  Array.prototype[Symbol.iterator] = {
    *two() {
      yield "a";
      yield "b";
    },
  }.two;
  try {
    expect(pick3([1, 2, 3])).toEqual(["a", "b", undefined]);
  } finally {
    Array.prototype[Symbol.iterator] = saved;
  }
  expect(pick3([1, 2, 3])).toEqual([1, 2, 3]);
});

test("a changed %ArrayIteratorPrototype%.next is used", () => {
  const proto = Object.getPrototypeOf([][Symbol.iterator]());
  const saved = proto.next;
  let calls = 0;
  proto.next = {
    next() {
      calls++;
      return saved.call(this);
    },
  }.next;
  try {
    expect(pick3([4, 5, 6])).toEqual([4, 5, 6]);
    expect(calls).toBe(3);
  } finally {
    proto.next = saved;
  }
});

test("a subclass with its own iterator is iterated", () => {
  class Rev extends Array {
    *[Symbol.iterator]() {
      const copy = [];
      this.forEach((v) => copy.unshift(v));
      yield* copy;
    }
  }
  const src = Rev.from([1, 2, 3]);
  expect(pick3(src)).toEqual([3, 2, 1]);
});

test("an iterator return method on the array iterator's chain is called", () => {
  const proto = Object.getPrototypeOf([][Symbol.iterator]());
  let closed = 0;
  proto.return = {
    return() {
      closed++;
      return {};
    },
  }.return;
  try {
    const [a] = [1, 2, 3];
    expect(a).toBe(1);
    expect(closed).toBe(1);
  } finally {
    delete proto.return;
  }
});
