/*---
description: Array.prototype.values returns an iterator over array values
features: [Array.prototype.values, Iterator]
---*/

test("returns an iterator over array values", () => {
  const arr = [10, 20, 30];
  const iter = arr.values();
  expect(iter.next().value).toBe(10);
  expect(iter.next().value).toBe(20);
  expect(iter.next().value).toBe(30);
  expect(iter.next().done).toBe(true);
});

test("done is false until exhausted", () => {
  const iter = [1].values();
  const first = iter.next();
  expect(first.value).toBe(1);
  expect(first.done).toBe(false);
  expect(iter.next().done).toBe(true);
});

test("returns undefined value when done", () => {
  const iter = [].values();
  const result = iter.next();
  expect(result.value).toBe(undefined);
  expect(result.done).toBe(true);
});

test("works with spread operator", () => {
  const arr = [1, 2, 3];
  expect([...arr.values()]).toEqual([1, 2, 3]);
});

test("generic receiver iterates array-like values", () => {
  const obj = { 0: 'a', 1: 'b', length: 2 };
  const iter = Array.prototype.values.call(obj);
  expect(iter.next().value).toBe('a');
  expect(iter.next().value).toBe('b');
  expect(iter.next().done).toBe(true);
});

test("array iterator prototype owns next with spec descriptor", () => {
  const proto = Object.getPrototypeOf([].values());
  const descriptor = Object.getOwnPropertyDescriptor(proto, "next");

  expect(Object.prototype.hasOwnProperty.call(proto, "next")).toBe(true);
  expect(typeof descriptor.value).toBe("function");
  expect(descriptor.writable).toBe(true);
  expect(descriptor.enumerable).toBe(false);
  expect(descriptor.configurable).toBe(true);
});

test("a hole yields the value inherited from the prototype chain", () => {
  const arr = [1, , 3];
  expect([...arr.values()]).toEqual([1, undefined, 3]);
  Array.prototype[1] = "inherited";
  try {
    expect([...arr.values()]).toEqual([1, "inherited", 3]);
    const seen = [];
    for (const value of arr) {
      seen.push(value);
    }
    expect(seen).toEqual([1, "inherited", 3]);
  } finally {
    delete Array.prototype[1];
  }
});

test("an index defined as an accessor runs its getter at each step", () => {
  const arr = [1, 2, 3];
  let reads = 0;
  Object.defineProperty(arr, "1", {
    get() {
      reads += 1;
      return "computed";
    },
    configurable: true,
  });
  expect([...arr.values()]).toEqual([1, "computed", 3]);
  expect(reads).toBe(1);
});

test("elements appended or replaced during iteration are observed", () => {
  const arr = [1, 2, 3];
  const seen = [];
  for (const value of arr) {
    seen.push(value);
    if (value === 1) {
      arr[2] = "replaced";
      arr.push("appended");
    }
  }
  expect(seen).toEqual([1, 2, "replaced", "appended"]);
});

test("elements removed during iteration end it early", () => {
  const arr = [1, 2, 3, 4];
  const seen = [];
  for (const value of arr) {
    seen.push(value);
    if (value === 2) {
      arr.length = 2;
    }
  }
  expect(seen).toEqual([1, 2]);
});

describe("next reads the index before the length", () => {
  const makeSteppingArrayLike = (log) => {
    const state = { iter: undefined, nested: false };
    state.arrayLike = {
      0: "a",
      1: "b",
      get length() {
        if (!state.nested) {
          state.nested = true;
          log.push(state.iter.next().value);
        }
        return 2;
      },
    };
    return state;
  };

  test("for-of: a step taken inside the length getter does not move the outer step", () => {
    const nestedValues = [];
    const state = makeSteppingArrayLike(nestedValues);
    state.iter = Array.prototype.values.call(state.arrayLike);
    const seen = [];
    for (const value of state.iter) {
      seen.push(value);
    }
    expect(nestedValues).toEqual(["a"]);
    expect(seen).toEqual(["a", "b"]);
  });

  test("spread: a step taken inside the length getter does not move the outer step", () => {
    const nestedValues = [];
    const state = makeSteppingArrayLike(nestedValues);
    state.iter = Array.prototype.values.call(state.arrayLike);
    expect([...state.iter]).toEqual(["a", "b"]);
    expect(nestedValues).toEqual(["a"]);
  });

  test("the outer step reads the array it held even when the getter finished the iterator", () => {
    let iter;
    let nested = false;
    const nestedResults = [];
    const arrayLike = {
      0: "a",
      get length() {
        if (!nested) {
          nested = true;
          nestedResults.push(iter.next(), iter.next());
        }
        return 1;
      },
    };
    iter = Array.prototype.values.call(arrayLike);
    const outer = iter.next();
    expect(nestedResults[0]).toEqual({ value: "a", done: false });
    expect(nestedResults[1]).toEqual({ value: undefined, done: true });
    expect(outer).toEqual({ value: "a", done: false });
    expect(iter.next()).toEqual({ value: undefined, done: true });
  });

  test("the array the step holds survives a collection after the getter finished the iterator", () => {
    let iter;
    const makeIterator = () => {
      let nested = false;
      return Array.prototype.values.call({
        0: { tag: "kept" },
        get length() {
          if (!nested) {
            nested = true;
            iter.next();
            iter.next();
          }
          return {
            valueOf() {
              Goccia.gc();
              return 1;
            },
          };
        },
      });
    };
    iter = makeIterator();
    const outer = iter.next();
    expect(outer.done).toBe(false);
    expect(outer.value.tag).toBe("kept");
    expect(iter.next().done).toBe(true);
  });

  test("a Proxy's length trap that steps the iterator does not move the outer step", () => {
    let iter;
    let nested = false;
    let nestedValue;
    const target = { 0: "a", 1: "b", length: 2 };
    const proxy = new Proxy(target, {
      get(t, key, receiver) {
        if (key === "length" && !nested) {
          nested = true;
          nestedValue = iter.next().value;
        }
        return Reflect.get(t, key, receiver);
      },
    });
    iter = Array.prototype.values.call(proxy);
    expect(iter.next().value).toBe("a");
    expect(nestedValue).toBe("a");
    expect(iter.next().value).toBe("b");
    expect(iter.next().done).toBe(true);
  });
});
