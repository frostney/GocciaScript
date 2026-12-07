/*---
description: Shorthand properties with default values named async, get, or set in destructuring assignment patterns (ES2026 §13.2.5)
features: [destructuring, async-await, generators, getter-setter]
---*/

describe("shorthand defaults named async, get, or set in destructuring assignments", () => {
  test("shorthand default named async in object destructuring assignment", () => {
    let async;
    ({ async = 1 } = {});
    expect(async).toBe(1);
  });

  test("shorthand default named get in object destructuring assignment", () => {
    let get;
    ({ get = 1 } = {});
    expect(get).toBe(1);
  });

  test("shorthand default named set in object destructuring assignment", () => {
    let set;
    ({ set = 1 } = {});
    expect(set).toBe(1);
  });

  test("present properties override shorthand defaults for async, get, and set", () => {
    let async;
    let get;
    let set;
    ({ async = 1, get = 2, set = 3 } = { async: 10, get: 20, set: 30 });
    expect([async, get, set]).toEqual([10, 20, 30]);
  });

  test("undefined triggers shorthand default while null preserves null", () => {
    let async;
    let get;
    ({ async = 1, get = 2 } = { async: undefined, get: null });
    expect(async).toBe(1);
    expect(get).toBe(null);
  });

  test("shorthand default named async inside an array assignment pattern", () => {
    let async;
    [{ async = 3 }] = [{}];
    expect(async).toBe(3);
  });

  test("shorthand default named get inside an array assignment pattern", () => {
    let get;
    [{ get = 4 }] = [{}];
    expect(get).toBe(4);
  });

  test("shorthand default named set inside an array assignment pattern", () => {
    let set;
    [{ set = 5 }] = [{}];
    expect(set).toBe(5);
  });

  test("shorthand default named async inside a nested object assignment pattern", () => {
    let async;
    ({ a: { async = 2 } } = { a: {} });
    expect(async).toBe(2);
  });

  test("shorthand default named get inside a nested object assignment pattern", () => {
    let get;
    ({ a: { get = 6 } } = { a: {} });
    expect(get).toBe(6);
  });

  test("shorthand default named set inside a nested object assignment pattern", () => {
    let set;
    ({ a: { set = 7 } } = { a: {} });
    expect(set).toBe(7);
  });

  test("shorthand default named get in a for...of assignment target", () => {
    let get;
    const seen = [];
    for ({ get = 1 } of [{}, { get: 9 }]) {
      seen.push(get);
    }
    expect(seen).toEqual([1, 9]);
  });

  test("shorthand default named async in a for...of assignment target", () => {
    let async;
    const seen = [];
    for ({ async = 2 } of [{}, { async: 8 }]) {
      seen.push(async);
    }
    expect(seen).toEqual([2, 8]);
  });

  test("shorthand default named set in a for...of assignment target", () => {
    let set;
    const seen = [];
    for ({ set = 3 } of [{}, { set: 7 }]) {
      seen.push(set);
    }
    expect(seen).toEqual([3, 7]);
  });

  test("shorthand default whose initializer is a nested destructuring assignment pattern", () => {
    let async;
    let get;
    ({ async = ({ get = 2 } = {}) } = {});
    expect(async).toEqual({});
    expect(get).toBe(2);
  });

  test("shorthand default whose initializer is an arrow function", () => {
    let get;
    ({ get = () => 42 } = {});
    expect(get.name).toBe("get");
    expect(get()).toBe(42);
  });

  test("shorthand default whose initializer is an async arrow function", async () => {
    let async;
    ({ async = async () => 1 } = {});
    expect(async.name).toBe("async");
    expect(await async()).toBe(1);
  });

  test("line break between get and = in shorthand default assignment", () => {
    let get;
    ({
      get
        = 1,
    } = {});
    expect(get).toBe(1);
  });

  test("line break between set and = in shorthand default assignment", () => {
    let set;
    ({
      set
        = 1,
    } = {});
    expect(set).toBe(1);
  });

  test("line break between async and = in shorthand default assignment", () => {
    let async;
    ({
      async
        = 1,
    } = {});
    expect(async).toBe(1);
  });
});

describe("neighboring valid contextual property and destructuring forms", () => {
  test("shorthand default named get in a binding declaration", () => {
    const { get = 2 } = {};
    expect(get).toBe(2);
  });

  test("shorthand default named async in an arrow parameter", () => {
    const fn = ({ async = 1 }) => async;
    expect(fn({})).toBe(1);
  });

  test("shorthand default named of in an object destructuring assignment", () => {
    let of;
    ({ of = 1 } = {});
    expect(of).toBe(1);
  });

  test("renamed target with static key and default in an object destructuring assignment", () => {
    let s;
    ({ static: s = 1 } = {});
    expect(s).toBe(1);
  });

  test("object literal async method remains valid", async () => {
    const obj = {
      async run() {
        return 1;
      },
    };
    expect(await obj.run()).toBe(1);
  });

  test("object literal generator method remains valid", () => {
    const obj = {
      *gen() {
        yield 2;
      },
    };
    expect(obj.gen().next().value).toBe(2);
  });

  test("object literal getter and setter remain valid", () => {
    let stored = 0;
    const obj = {
      get value() {
        return stored;
      },
      set value(next) {
        stored = next;
      },
    };
    obj.value = 3;
    expect(obj.value).toBe(3);
  });

  test("object literal method named async remains valid", () => {
    const obj = {
      async() {
        return 4;
      },
    };
    expect(obj.async()).toBe(4);
  });

  test("object literal method named get remains valid", () => {
    const obj = {
      get() {
        return 5;
      },
    };
    expect(obj.get()).toBe(5);
  });

  test("object literal method named set remains valid", () => {
    const obj = {
      set(v) {
        return v + 1;
      },
    };
    expect(obj.set(5)).toBe(6);
  });
});
